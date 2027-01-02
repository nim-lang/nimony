#       Nimony
# (c) Copyright 2024 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

## Dependency analysis for Nimony.

#[

- Build the graph. Every node is a list of files representing the main source file plus its included files.
  - for this we also need the config so that the paths can be resolved properly
- Every node also has a list of dependencies. Every single dependency is a dependency to a modules's interface!

]#

when defined(nimony):
  {.feature: "lenientnils".}
  {.feature: "untyped".}
import std/[os, tables, sets, syncio, hashes, assertions, strutils, times, formatfloat, dirs, paths, algorithm]
import semos, nifconfig, nimony_model, semdata, langmodes, preparse
from reporters import shortenDir, infoToStr, Reporter, warn, error, useColors
import ".." / gear2 / modnames
import ".." / lib / [tooldirs, nifindexes, nifchecksums, symparser, docpaths, argsfinder, vfs, lengiface]
import platform
import ".." / models / nifindex_tags

include ".." / lib / nifprelude
include ".." / lib / compat2
import ".." / lib / nifreader as rd
from ".." / lib / nifcoreparse import parse

type
  FilePair = object
    nimFile: string # can now also be a .nif file. This is used for the eval feature where Nimony
                    # calls itself for an extracted code snippet that must run at compile time.
    modname: string
    std: bool ## a stdlib module (`semos.inStdcache`, never the root): its
              ## frontend artifacts and shared `.x.nif` are in
              ## `config.stdcachePath`, see `stdCacheDir`
    sharedParse: bool ## `semos.inStdcache`, the root included: builds started
                      ## from any directory share the file's parse, so it
                      ## keeps its absolute path (`semos.parserFlags`). The
                      ## root of a stdlib plugin's sub-compile is one; its
                      ## nimcache is in the stdlib cache (`buildPluginInto`).

func cacheDir(config: NifConfig; f: FilePair): string =
  if f.std: config.stdcachePath else: config.nifcachePath

func indexFile(config: NifConfig; f: FilePair; bundle: string; preserveDocs = false): string =
  config.cacheDir(f) / bundle / f.modname & (if preserveDocs: ".sc.idx.nif" else: ".s.idx.nif")

proc parsedFile(config: NifConfig; f: FilePair; preserveDocs = false): string =
  ## `.p.nif` for normal builds, `.pc.nif` (parsed-with-comments) for `nimony doc`.
  ## Splitting the artifact keeps both cache populations valid simultaneously,
  ## so `nimony c` and `nimony doc` on the same project don't fight each other.
  ## A module given as a `.nif` file is parsed already, under its own name.
  parsedPath(config.cacheDir(f), f.modname, f.sharedParse or f.nimFile.endsWith(".nif"),
             if preserveDocs: ".pc.nif" else: ".p.nif")
proc depsFile(config: NifConfig; f: FilePair; preserveDocs = false): string =
  config.parsedFile(f, preserveDocs).changeFileExt(".deps.nif")
func deps2File(config: NifConfig; f: FilePair): string = config.cacheDir(f) / f.modname & ".s.deps.nif"
func semmedFile(config: NifConfig; f: FilePair; bundle: string; preserveDocs = false): string =
  ## `.s.nif` for normal builds, `.sc.nif` (semmed-with-comments) for `nimony doc`.
  ## Mirrors the `.p.nif` / `.pc.nif` split so the doc and code-gen flows
  ## don't trample each other's post-sem artifact.
  config.cacheDir(f) / bundle / f.modname & (if preserveDocs: ".sc.nif" else: ".s.nif")
func docOutDir(config: NifConfig): string =
  ## User-facing destination for `nimony doc`. Honors `--outdir:DIR`; default
  ## is `htmldocs/` (matches Nim's convention).
  if config.outDir.len > 0: config.outDir
  else: "htmldocs"
proc docRelpath(f: FilePair; projectRoot, stdlibRoot: string): string =
  ## Source-derived html relpath, shared by deps.nim (which declares the
  ## output) and dagon (which synthesises the cross-link URL). `nimFile` may
  ## have been recorded relative to the original cwd (when imports resolved
  ## paths against a non-cwd module) — absolutise so the root-prefix tests
  ## match. Slash-normalised so Windows builds produce the same artifacts as
  ## POSIX builds and so `deriveRelpath`'s prefix match agrees with
  ## already-normalised `projectRoot`/`stdlibRoot`.
  deriveRelpath(toUnixPath(toAbsolutePath(f.nimFile)), projectRoot, stdlibRoot)
proc docFile(config: NifConfig; f: FilePair; projectRoot, stdlibRoot: string): string =
  docOutDir(config) / docRelpath(f, projectRoot, stdlibRoot)
func indexHtmlFile(config: NifConfig): string =
  docOutDir(config) / "theindex.html"
func docIdxFile(config: NifConfig; f: FilePair): string =
  ## Build-cache sidecar; stays under `nifcachePath` even when the user-facing
  ## HTML is redirected via `--outdir`. Not user-relevant; uses the modname
  ## hash so it can't collide regardless of source layout.
  config.nifcachePath / "docs" / f.modname & ".docidx"
func backendTag(config: NifConfig): string =
  ## The `<nimcache>/` subdirectory this build's backend owns. See
  ## `modnames.BackendDirC` for why every backend needs one.
  case config.backend
  of backendC: BackendDirC
  of backendLLVM: BackendDirLLVM
  of backendNative: BackendDirNative
  of backendWasm: BackendDirWasm
  of backendJs: BackendDirJs

func backendDirName(config: NifConfig; f: FilePair): string =
  ## Name (relative to the nimcache) of the per-main-module directory that
  ## holds everything from DCE onward: `<tag>/<mainmod>`. Those artifacts are
  ## main-specific (a different main means a different live set) and live
  ## inside the backend's own directory like every other backend artifact.
  config.backendTag / f.modname

func stdBackendDir(config: NifConfig): string =
  ## The stdlib's `.x.nif` for this backend. Besides the frontend key (which
  ## names `stdcachePath`) they depend on the options `sharedBackendMemo`
  ## lists for a nimcache of its own; here those name the directory, as every
  ## build with them shares it.
  var key = $config.optLevel & "\0" & config.layoutFile
  if config.jsBrowser: key.add "\0browser"
  config.stdcachePath / config.backendTag & "-" & uhashBase36(key)

func hexedOutDir(config: NifConfig; f: FilePair): string =
  if f.std: config.stdBackendDir else: config.nifcachePath / config.backendTag

func hexedFile(config: NifConfig; f: FilePair): string =
  ## hexer's output for an imported module: shared by every main module built
  ## with this backend, but not between backends.
  config.hexedOutDir(f) / f.modname & ".x.nif"
func lengcFile(config: NifConfig; f: FilePair; backendDir: string = ""): string =
  let base = if backendDir.len > 0: config.nifcachePath / backendDir else: config.nifcachePath
  base / f.modname & ".c.nif"
func optimizedFile(config: NifConfig; f: FilePair; backendDir: string = ""): string =
  ## Shoggoth rewrites `<modname>.c.nif` into this; `lengc` consumes
  ## it instead. The extra extension keeps the input intact and still extracts
  ## to the same `modname` (splitModulePath stops at the first dot), so lengc's
  ## derived output filename is unchanged.
  let base = if backendDir.len > 0: config.nifcachePath / backendDir else: config.nifcachePath
  base / f.modname & ".oc.nif"

func cFile(config: NifConfig; f: FilePair; backendDir: string = ""): string =
  let base = if backendDir.len > 0: config.nifcachePath / backendDir else: config.nifcachePath
  base / f.modname & ".c"
func llFile(config: NifConfig; f: FilePair; backendDir: string = ""): string =
  let base = if backendDir.len > 0: config.nifcachePath / backendDir else: config.nifcachePath
  base / f.modname & ".ll"
func asmFile(config: NifConfig; f: FilePair; backendDir: string = ""): string =
  ## arkham rewrites `<modname>.c.nif` (or `.oc.nif`) into this typed asm-NIF.
  ## nifasm consumes the main module's file (by path) and resolves the dependent
  ## modules from disk by suffix, trying `<suffix>.asm.nif` then `<suffix>.nif`
  ## (see nifasm's `openForeignModule`). Each carries an embedded `(.index)` so
  ## no reindex pass is needed.
  let base = if backendDir.len > 0: config.nifcachePath / backendDir else: config.nifcachePath
  base / f.modname & ".asm.nif"
func wasmFile(config: NifConfig; f: FilePair; backendDir: string = ""): string =
  ## jorogumo's whole-program `w` output; the appConsole naming rules of `exeFile`
  ## (`--out`/`--outdir` overrides, else nimcache) with a fixed `.wasm` ext.
  let baseName = f.nimFile.splitFile.name
  let base = if backendDir.len > 0: config.nifcachePath / backendDir else: config.nifcachePath
  if config.outFile.len > 0 or config.outDir.len > 0:
    let nameOnly = if config.outFile.len > 0: config.outFile else: baseName
    let withExt =
      if nameOnly.splitFile.ext.len > 0: nameOnly
      else: nameOnly.addFileExt("wasm")
    if config.outDir.len > 0: config.outDir / withExt
    else: withExt
  else:
    base / baseName.addFileExt("wasm")

func jsFile(config: NifConfig; f: FilePair; backendDir: string = ""): string =
  ## jorogumo's whole-program `j` output; the naming rules of `exeFile`
  ## (`--out`/`--outdir` overrides, else nimcache) with a fixed `.js` ext.
  let baseName = f.nimFile.splitFile.name
  let base = if backendDir.len > 0: config.nifcachePath / backendDir else: config.nifcachePath
  if config.outFile.len > 0 or config.outDir.len > 0:
    let nameOnly = if config.outFile.len > 0: config.outFile else: baseName
    let withExt =
      if nameOnly.splitFile.ext.len > 0: nameOnly
      else: nameOnly.addFileExt("js")
    if config.outDir.len > 0: config.outDir / withExt
    else: withExt
  else:
    base / baseName.addFileExt("js")

func genFile(config: NifConfig; f: FilePair; backendDir: string = ""): string =
  case config.backend
  of backendC: config.cFile(f, backendDir)
  of backendLLVM: config.llFile(f, backendDir)
  of backendNative: config.asmFile(f, backendDir)
  of backendWasm: config.lengcFile(f, backendDir)  # jorogumo `w` reads Leng directly
  of backendJs: config.lengcFile(f, backendDir)    # jorogumo `j` reads the same file
func objFile(config: NifConfig; f: FilePair; backendDir: string = ""): string =
  let base = if backendDir.len > 0: config.nifcachePath / backendDir else: config.nifcachePath
  base / f.modname & ".o"

# It turned out to be too annoying in practice to have the exe file in
# the current directory per default so we now put it into the nifcache too:
# DCE and everything after is main-specific (different DCE outcomes); use backendDir.
func exeFile(config: NifConfig; f: FilePair; backendDir: string = ""): string =
  # `--out:PATH` / `--outdir:DIR` override the default
  # `<nimcache>/<backendDir>/<basename>.exe` location for executables.
  # `outDir` / `outFile` are populated by the CLI parser per Nim's
  # semantics (see `cli.nim`'s "out"/"outdir" handlers). Lib and
  # staticlib paths still derive from nimcache — extension fix-ups for
  # those are platform-specific and not in scope yet.
  let baseName = f.nimFile.splitFile.name
  let base = if backendDir.len > 0: config.nifcachePath / backendDir else: config.nifcachePath
  case config.appType
  of appConsole, appGui:
    if config.outFile.len > 0 or config.outDir.len > 0:
      let nameOnly = if config.outFile.len > 0: config.outFile else: baseName
      let withExt = config.executableName(nameOnly, config.backend == backendNative)
      if config.outDir.len > 0: config.outDir / withExt
      else: withExt
    else:
      base / config.executableName(baseName, config.backend == backendNative)
  of appLib:
    if config.targetOS == osWindows:
      base / baseName.addFileExt("dll")
    elif config.targetOS in {osMacosx, osIos}:
      base / ("lib" & baseName & ".dylib")
    else:
      base / ("lib" & baseName & ".so")
  of appStaticLib:
    if config.targetOS == osWindows:
      base / baseName.addFileExt("lib")
    else:
      base / ("lib" & baseName & ".a")

type
  SemmedRole = enum
    RoleIrrelevant ## sem did not consult `isMainModule` (or never ran)
    SemmedAsMain   ## sem ran with `--isMain`
    SemmedAsLib    ## sem ran without it

  Node = ref object
    files: seq[FilePair]
    deps: seq[int] # index into c.nodes
    id, parent: int
    active: int
    includeStack: seq[string] ## the include files being traversed. Per module, like
                              ## sem's: an imported module may include the same file
    isSystem: bool
    plugin: string
    cyclicFiles: seq[int] ## indices into `files` that are cyclic module members (need separate outputs)
    plugins: HashSet[string] ## exe basenames of the `{.plugin.}`s this module may
                             ## run: the ones it declares plus, after
                             ## `propagatePlugins`, those of its import closure
    fileDeps: seq[string] ## the `(dependency …)` list the previous build's nimsem
                          ## left in `.s.deps.nif`: files a plugin or a `slurp`
                          ## read while semchecking this module
    semmedRole: SemmedRole ## the `(ismainmodule …)` entry of the same file
    semmedKey: string ## its `(optionkey …)` entry: the options the module's
                      ## `.s.nif` was made with, see `optionKey`
    semmedRecorded: bool ## the `.s.deps.nif` exists: some nimsem finished
                         ## this module and recorded the role and options above

  Command* = enum
    DoCheck, # like `nim check`
    DoTranslate, # translate to C like "nim --compileOnly"
    DoCompile, # like `nim c` but with nifler
    DoRun, # like `nim run`
    DoDoc # like `nim doc`: front-end then dagon backend

  BuildFlag* = enum
    ForceRebuild   ## passes `--force` to nifmake (rebuild all)
    SilentMake     ## suppress make output
    Profile        ## ask nifmake to print its timing profile
    Report         ## ask nifmake to print machine-readable invocation counts
    Stats          ## after build, print total LOC + module count across the dep graph
    FullCheck      ## `check --fullCheck`: also run hexer over the project's modules

  CFile = object
    name: string        ## the source, relative to the cwd
    objStem: string     ## object name without the hash suffix, see `sharedObjFile`
    customArgs: string

  BackendTool = object
    ## A `{.build(builder, tool[, args[, linkflags]]).}` custom-backend routing
    ## entry: the module `modFile` has its Leng IR piped through `toolName` (a
    ## program built by `builder` from `toolSrc`). Built like a plugin (on demand)
    ## but scheduled like a tool (a node in the nifmake DAG).
    builder: string    ## generic builder command, e.g. "nimony c" / "nim c"
    toolSrc: string    ## the tool's Nim source path
    toolName: string   ## derived exe basename (the nifmake command name)
    args: string       ## extra args forwarded to the tool invocation
    modFile: FilePair  ## the module whose `.c.nif` is routed through the tool
    linkFlags: string  ## optional per-file link flags scoped to this module's
                       ## object in the link manifest ("" = none)

  Bundle = object
    ## A `{.bundle(builder, tool[, args]).}` custom-linker entry: when any module
    ## supplies one it overrides the final link step. `toolName` (built by
    ## `builder` from `toolSrc`) is handed the project link manifest + `args`.
    builder: string
    toolSrc: string
    toolName: string
    args: string

  DepContext = object
    forceRebuild: bool
    cmd: Command
    nifler, nimsem: string
    config: NifConfig
    stdOptionKey: string ## the option key of the modules in the stdlib cache;
                         ## that of every other one is `config.optionKey`
                         ## (`optionKey`)
    nodes: seq[Node]
    rootNode: Node
    processedModules: Table[string, int] # modname -> index to c.nodes
    pairs: Table[string, FilePair] ## source path -> its pair: an import edge names
                                   ## a module again for every importer, and naming one
                                   ## costs a path normalisation plus a `relativePath` per search path
    inPluginImports: bool ## a plugin may import the module that declares it
    moduleFlags: set[ModuleFlag]
    isGeneratingFinal: bool
    foundPlugins: HashSet[string]
    pluginSources: Table[string, string] ## exe basename -> resolved `.nim` source
                                         ## of every `{.plugin.}` in the graph
    toBuild: seq[CFile]
    linkFiles: seq[string] ## `{.link.}` objects/libraries, absolute, deduplicated
    backendTools: seq[BackendTool]
    bundles: seq[Bundle]
    passL: seq[string]
    passC: seq[string]

proc toPair(c: var DepContext; f: string): FilePair =
  if f.endsWith(".nif"):
    # For .p.nif files (e.g. from compile-time eval snippets), extract the
    # module suffix directly from the filename rather than recomputing it:
    result = FilePair(nimFile: f, modname: extractModuleSuffix(f))
  else:
    # `config.paths` and `config.stdcachePath` are fixed once a DepContext exists
    result = c.pairs.getOrDefault(f)
    if result.modname.len == 0:
      let shared = inStdcache(c.config, f)
      result = FilePair(nimFile: f, modname: moduleSuffix(f, c.config),
                        std: shared, sharedParse: shared)
      c.pairs[f] = result

proc modulePair(c: var DepContext; f: string): FilePair =
  ## `toPair` for a module, not an include file: a module's name must not
  ## start with a digit (doc/language.md, "Modules").
  let name = moduleNameFromPath(f)
  if name.len > 0 and name[0] in {'0'..'9'}:
    quit "Error: invalid module name: '" & name & "' (" & shortenDir(f) &
      "); a module name must not start with a digit"
  result = c.toPair(f)

proc processDep(c: var DepContext; n: var Cursor; current: Node)
proc traverseDeps(c: var DepContext; p: FilePair; current: Node)

proc processInclude(c: var DepContext; it: var Cursor; current: Node) =
  var files: seq[ImportedFilename] = @[]
  var x = it
  skip it
  x.into:  # (include …)
    while x.hasMore:
      var hasError = false
      filenameVal(x, files, hasError, allowAs = false)

      if hasError:
        discard "ignore wrong `include` statement"
      else:
        for f1 in items(files):
          if f1.plugin.len > 0:
            discard "ignore plugin include file, will cause an error in sem.nim"
            continue
          let f2 = resolveImport(c.config.paths, current.files[current.active].nimFile,
                                 c.config.expandMM(f1.path))
          # check for recursive include files:
          var isRecursive = false
          for i in 0 ..< current.includeStack.len:
            if current.includeStack[i] == f2:
              isRecursive = true
              break

          if not isRecursive and semos.fileExists(f2):
            let oldActive = current.active
            current.active = current.files.len
            current.files.add c.toPair(f2)
            current.includeStack.add f2
            traverseDeps(c, c.toPair(f2), current)
            current.includeStack.setLen current.includeStack.len - 1
            current.active = oldActive
          else:
            discard "ignore recursive include"

func wouldCreateCycle(c: var DepContext; current: Node; p: FilePair): bool =
  var it = current.id
  while it != -1:
    if c.nodes[it].files[0].modname == p.modname:
      return true
    it = c.nodes[it].parent
  return false

func entryOfCycle(c: DepContext; ancestor: int; current: Node): int =
  ## When node `ancestor` is still being traversed, i.e. lies on `current`'s
  ## parent chain, an edge into it from `current` closes an import cycle. The
  ## result is then the node through which the cycle left `ancestor`, else -1.
  ## Nodes are only created by plain imports, so that edge was a plain one.
  result = -1
  var it = current.id
  while it != -1:
    let parent = c.nodes[it].parent
    if parent == ancestor: return it
    it = parent

proc cycleError(c: DepContext; importer, imported: string) =
  ## Every import on a cycle must be `{.cyclic.}`: following them from
  ## whichever member the traversal reaches first then puts the whole cycle
  ## into that member's node, with no plain edge left inside the group.
  ## (nifler's deps output has no line information to point at.)
  quit "Error: import cycle: '" & shortenDir(importer) &
    "' imports '" & shortenDir(imported) &
    "' without {.cyclic.}; every import on a cycle needs it"

proc importSingleFile(c: var DepContext; f1: string; info: NifLineInfo;
                      current: Node; isSystem: bool) =
  let f2 = resolveImport(c.config.paths, current.files[current.active].nimFile, f1)
  if not semos.fileExists(f2): return
  let p = c.modulePair(f2)
  let existingNode = c.processedModules.getOrDefault(p.modname, -1)
  if existingNode == -1:
    var imported = Node(files: @[p], id: c.nodes.len, parent: current.id, isSystem: isSystem,
                        plugin: current.plugin)
    current.deps.add imported.id
    c.processedModules[p.modname] = imported.id
    c.nodes.add imported
    traverseDeps c, p, imported
  elif not c.isGeneratingFinal and not c.inPluginImports and
      (existingNode == current.id or entryOfCycle(c, existingNode, current) >= 0):
    # `.s.deps.nif` does not keep `{.cyclic.}`, so only the first pass knows
    # which import was meant to close the cycle.
    cycleError c, current.files[current.active].nimFile, p.nimFile
  else:
    # add the dependency anyway unless it creates a cycle:
    if wouldCreateCycle(c, current, p):
      # nimsem's `.s.deps.nif` lists `{.cyclic.}` imports as plain imports,
      # so for the backend graph a cycle is expected and only its edge is dropped:
      if not c.isGeneratingFinal and not c.inPluginImports:
        echo "cycle detected: ", current.files[0].nimFile, " <-> ", p.nimFile
    else:
      current.deps.add existingNode

proc processPluginImport(c: var DepContext; f: ImportedFilename; info: NifLineInfo; current: Node) =
  let f2 = resolveImport(c.config.paths, current.files[current.active].nimFile, f.path)
  if not semos.fileExists(f2): return
  let p = c.modulePair(f2)
  let existingNode = c.processedModules.getOrDefault(p.modname, -1)
  if existingNode == -1:
    var imported = Node(files: @[p], id: c.nodes.len,
                        parent: current.id, isSystem: false, plugin: f.plugin)
    current.deps.add imported.id
    c.processedModules[p.modname] = imported.id
    c.nodes.add imported
    c.foundPlugins.incl f.plugin
  else:
    current.deps.add existingNode

proc importCyclicModule(c: var DepContext; f1: string; info: NifLineInfo;
                        current: Node) =
  ## Add a cyclic import target to the current node's cycle group.
  let f2 = resolveImport(c.config.paths, current.files[current.active].nimFile, f1)
  if not semos.fileExists(f2): return
  let p = c.modulePair(f2)
  let existing = c.processedModules.getOrDefault(p.modname, -1)
  if existing == current.id:
    return # already a member of this group
  elif existing >= 0:
    let entry = entryOfCycle(c, existing, current)
    if entry >= 0:
      # The cycle was entered through a plain import, which gave the module
      # behind it a node of its own: name that import.
      let importer = c.nodes[existing]
      cycleError c, importer.files[importer.active].nimFile,
        c.nodes[entry].files[0].nimFile
    # A finished node is no cycle: an ordinary dependency, which sem treats
    # as a plain import since the target is not in the group.
    current.deps.add existing
    return
  # Add to current node as a cyclic group member:
  let idx = current.files.len
  current.files.add p
  current.cyclicFiles.add idx
  c.processedModules[p.modname] = current.id
  # Traverse the cyclic module's deps as part of this node:
  let oldActive = current.active
  current.active = idx
  traverseDeps c, p, current
  current.active = oldActive

proc evalDepCond(config: NifConfig; n: Cursor): bool =
  ## Evaluate a `when`-condition expression carried by a `(when ...)` import
  ## marker. Recognises `defined(IDENT)`, boolean `not`/`and`/`or`, the bool
  ## literals `true`/`false`, and falls back to *true* for anything more
  ## complex — the conservative choice, since a false negative here removes
  ## a valid dep from the build graph while a false positive only schedules
  ## a file that the semantic checker will then ignore.
  var n = n
  if n.isTagLit:
    case n.exprKind
    of CallX, CmdX, CallstrlitX, InfixX, PrefixX:
      inc n
      if not n.isIdent:
        return true
      let head = pool.strings[n.strId]
      inc n
      case head
      of "defined":
        if n.isIdent:
          result = config.isDefined(pool.strings[n.strId])
        elif n.isSymbol:
          var name = pool.symBasename(n.symId)
          result = config.isDefined(name)
        else:
          result = true
      of "not":
        result = not evalDepCond(config, n)
      of "and":
        result = evalDepCond(config, n)
        skip n
        if result: result = evalDepCond(config, n)
      of "or":
        result = evalDepCond(config, n)
        skip n
        if not result: result = evalDepCond(config, n)
      else:
        result = true  # unknown call — assume true
    of NotX:
      inc n
      result = not evalDepCond(config, n)
    of AndX:
      inc n
      result = evalDepCond(config, n)
      skip n
      if result: result = evalDepCond(config, n)
    of OrX:
      inc n
      result = evalDepCond(config, n)
      skip n
      if not result: result = evalDepCond(config, n)
    of ParX:
      # `(par X)` is just parenthesised grouping — descend into the body.
      # Without this, `not (a or b)` evaluates `not (par ...)` as the
      # conservative-true fallback, and the negation flips to false,
      # silently dropping the conditional `import` from the build graph.
      inc n
      result = evalDepCond(config, n)
    else:
      result = true  # unknown shape — assume true
  elif n.isIdent:
    case pool.strings[n.strId]
    of "true": result = true
    of "false": result = false
    else: result = true  # bare identifier we cannot evaluate — assume true
  else:
    result = true

proc whenMarkerHolds(c: DepContext; x: Cursor): bool =
  ## `(when COND COND ...)` — implicit AND across the children. All must hold
  ## for the import to be live. An empty `(when)` (legacy form, no children)
  ## is treated as live so older deps files keep working.
  assert x.isTagLit and x.stmtKind == WhenS
  var inner = x
  inner.into WhenS:
    while inner.hasMore:
      if not evalDepCond(c.config, inner):
        while inner.hasMore: skip inner  # mop-up before early-exit (return bypasses epilogue)
        return false
      skip inner
  result = true

proc processImport(c: var DepContext; it: var Cursor; current: Node) =
  let info = it.info
  var x = it
  skip it
  x.into:  # (import …)
    # Conditional imports carry a `(when COND...)` marker child. If we can
    # statically prove the condition is false against the active set of
    # `defined(...)` symbols, skip the import entirely. Otherwise step over
    # the marker and process the import normally — the conservative direction
    # for cross-compilation and for conditions we cannot evaluate.
    if x.stmtKind == WhenS:
      if not whenMarkerHolds(c, x):
        return
      skip x, SkipCond
    while x.hasMore:
      var files: seq[ImportedFilename] = @[]
      var hasError = false
      importedFilename(x, files, hasError)
      if hasError:
        discard "ignore wrong `import` statement"
      else:
        for f in files:
          if f.isCyclic:
            importCyclicModule c, f.path, info, current
          elif f.plugin.len == 0:
            importSingleFile c, f.path, info, current, false
          else:
            processPluginImport c, f, info, current

proc processSingleImport(c: var DepContext; it: var Cursor; current: Node) =
  # process `from import` and `import except` which have a single module expression
  let info = it.info
  var x = it
  skip it
  var files: seq[ImportedFilename] = @[]
  var hasError = false
  x.into:  # (fromimport …) / (importexcept …)
    if x.stmtKind == WhenS:
      if not whenMarkerHolds(c, x):
        return
      skip x, SkipCond  # step past conditional marker, same as processImport
    filenameVal(x, files, hasError, allowAs = true)
    while x.hasMore: skip x  # (the rest of the children are the included/excluded names; processed elsewhere)
  if hasError:
    discard "ignore wrong `from` statement"
  else:
    for f in files:
      if f.plugin.len == 0:
        importSingleFile c, f.path, info, current, false
      else:
        processPluginImport c, f, info, current
      break

proc pluginExe(c: DepContext; name: string): string =
  ## Where `semos.runPlugin` looks for the plugin: the same `pluginExePath`.
  pluginExePath(c.config, c.pluginSources.getOrDefault(name))

proc isStdPlugin(c: DepContext; name: string): bool =
  inStdcache(c.config, c.pluginSources.getOrDefault(name))

proc importPluginImports(c: var DepContext; src: string; current: Node)

proc processPlugin(c: var DepContext; it: var Cursor; current: Node) =
  ## `(plugin [(when COND...)] "name")`: nifler's deps-file entry for a
  ## `{.plugin: "name".}` pragma. The name resolves relative to the declaring
  ## file exactly as `semos.runPlugin` resolves it.
  ##
  ## Not scheduled for building when this build is a plugin build
  ## (`-d:nimonyPlugin`, set by `semos.pluginCompileCmd`): plugins are leaves of
  ## the build graph. A plugin whose source imports its declaring module would
  ## otherwise require itself, and the nested builds would recurse without end.
  ## Should such a plugin actually run another plugin at compile time,
  ## `runPlugin`'s lazy fallback still builds that one on demand. The plugin's
  ## imports join the program either way.
  var x = it
  skip it
  let isPluginBuild = c.config.isDefined("nimonyPlugin")
  x.into:  # (plugin …)
    if x.stmtKind == WhenS:
      if not whenMarkerHolds(c, x):
        return
      skip x, SkipCond
    while x.hasMore:
      if x.isStringLit:
        let name = pool.strings[x.strId]
        let src = resolveFile(c.config.paths, current.files[current.active].nimFile, name)
        if semos.fileExists(src):
          if not isPluginBuild:
            let exeName = moduleSuffix(src, c.config)
            current.plugins.incl exeName
            if not c.pluginSources.hasKey(exeName):
              c.pluginSources[exeName] = src
          importPluginImports c, src, current
      skip x

proc processBuild(c: var DepContext; it: var Cursor; current: Node) =
  it.into:  # (build …)
    while it.hasMore:
      assert it.exprKind == TupX
      var x = it
      skip it
      x.into TupX:
        assert x.isStringLit
        let typ = pool.strings[x.strId]
        inc x
        assert x.isStringLit
        let path = pool.strings[x.strId]
        inc x
        assert x.isStringLit
        let args = pool.strings[x.strId]
        inc x
        var linkFlags = ""        # optional 4th field (`.build` per-file link flags)
        if x.isStringLit:
          linkFlags = pool.strings[x.strId]
          inc x
        while x.hasMore: skip x
        if typ in ["C", "ObjC", "Cpp", "ObjCpp"]:
          # `.compile` foreign source -> object file, linked into the program.
          # The first field is a C-family language (set by `addBuildTarget`);
          # the optional 4th field is the object name the tuple form
          # `{.compile: ("*.c", "$1.o").}` asked for.
          var objStem = splitFile(path).name
          if linkFlags.len > 0:
            objStem = linkFlags
            if objStem.endsWith(".o"): objStem.setLen objStem.len - 2
          c.toBuild.add CFile(name: path, objStem: objStem, customArgs: args)
        else:
          # `{.build(builder, tool, args[, linkflags]).}` — a custom backend routes
          # this module's Leng IR through `tool`. The first field is the generic
          # builder command (e.g. `"nimony c"`), distinct from a `.compile`
          # language token above.
          c.backendTools.add BackendTool(builder: typ, toolSrc: path,
            toolName: splitFile(path).name, args: args, modFile: current.files[0],
            linkFlags: linkFlags)

proc processBundle(c: var DepContext; it: var Cursor) =
  ## Read a `(bundle (tup builder tool args)…)` node (`.bundle` pragma): a custom
  ## linker tool that overrides the final link step.
  it.into:  # (bundle …)
    while it.hasMore:
      assert it.exprKind == TupX
      var x = it
      skip it
      x.into TupX:
        assert x.isStringLit
        let builder = pool.strings[x.strId]
        inc x
        assert x.isStringLit
        let path = pool.strings[x.strId]
        inc x
        var args = ""
        if x.isStringLit:
          args = pool.strings[x.strId]
          inc x
        while x.hasMore: skip x
        c.bundles.add Bundle(builder: builder, toolSrc: path,
          toolName: splitFile(path).name, args: args)

proc processDep(c: var DepContext; n: var Cursor; current: Node) =
  case stmtKind(n)
  of ImportS:
    processImport c, n, current
  of IncludeS:
    assert not c.isGeneratingFinal
    processInclude c, n, current
  of FromimportS, ImportexceptS:
    processSingleImport c, n, current
  of ExportS:
    discard "ignore `export` statement"
    skip n
  of NoStmt:
    if n.cursorTagId == TagId(BuildIdx):
      processBuild c, n, current
    elif n.cursorTagId == TagId(BundleIdx):
      processBundle c, n
    elif n.cursorTagId == TagId(LinkIdx):
      n.into:  # (link …)
        while n.hasMore:
          assert n.isStringLit
          let f = pool.strings[n.strId]
          if f notin c.linkFiles: c.linkFiles.add f
          inc n
    elif n.cursorTagId == TagId(PluginP):
      processPlugin c, n, current
    elif n.cursorTagId == TagId(EnableTraceP):
      # `(enableTrace [(when COND...)])`: nifler's entry for `{.enableTrace.}`
      # in the runtime's `nimTraceRef`
      n.into:
        if not n.hasMore or whenMarkerHolds(c, n):
          c.config.cycles = true
        while n.hasMore: skip n
    elif n.cursorTagId == TagId(PassLP):
      n.into:  # (passL …)
        while n.hasMore:
          assert n.isStringLit
          # A single `{.passL.}` value may hold several flags (e.g.
          # `-framework Foundation`). nifmake quotes each StringLit as a single argv
          # token, so split into whitespace-separated flags here — otherwise the
          # linker sees `-framework Foundation` as a single unknown argument.
          let flags = pool.strings[n.strId]
          for flag in splitWhitespace(flags):
            c.passL.add flag
          inc n
    elif n.cursorTagId == TagId(PassCP):
      n.into:  # (passC …)
        while n.hasMore:
          assert n.isStringLit
          let flags = pool.strings[n.strId]
          for flag in splitWhitespace(flags):
            c.passC.add flag
          inc n
    else:
      skip n
  else:
    #echo "IGNORING ", toString(n, false)
    skip n

proc processDeps(c: var DepContext; n: Cursor; current: Node) =
  var n = n
  if n.isTagLit and globalTags.tags[n.cursorTagId] == "stmts":
    n.into:
      while n.hasMore:
        processDep c, n, current

proc getLastModTime(path: string): int64 =
  ## `getLastModificationTime` raises on transient I/O errors. We only use
  ## the result for staleness comparisons, so any failure should fall through
  ## to "rebuild needed" — returning -1 makes that automatic: `-1 > anything`
  ## is false (so we don't skip rebuilds), and `-1 == -1` (when both paths
  ## fail) is also not `>`, so we still rebuild.
  ##
  ## Nanoseconds, the resolution nifmake compares with: in whole seconds, a
  ## source edited in the same second its `.p.nif` was written would look
  ## older than it, and be parsed again on every build.
  try:
    result = vfsMtime(path)
  except:
    result = -1'i64

proc execNifler(c: var DepContext; f: FilePair) =
  # File can be a .nif file, if so, we don't need to run nifler.
  if f.nimFile.endsWith(".nif"):
    return
  let preserveDocs = c.cmd == DoDoc
  let output = c.config.parsedFile(f, preserveDocs)
  let depsFile = c.config.depsFile(f, preserveDocs)
  var srcTime = getLastModTime(f.nimFile)
  if f.sharedParse:
    # the parser is an input as well, as the compiler is of the stdlib's sem
    # nodes (`generateSemInstructions`): a parse an older parser left relative
    # to its build's directory is made again
    srcTime = max(srcTime, getLastModTime(c.nifler))
  if not c.forceRebuild and semos.fileExists(output) and
      semos.fileExists(f.nimFile) and getLastModTime(output) > srcTime and
      semos.fileExists(depsFile) and getLastModTime(depsFile) > srcTime:
    discard "nothing to do"
  else:
    var flags = parserFlags(f.sharedParse)
    if preserveDocs: flags.add "--docs"
    runParser c.nifler, flags, f.nimFile, output

proc importSystem(c: var DepContext; current: Node) =
  let p = c.toPair(stdlibFile("std/system.nim"))
  var existingNode = c.processedModules.getOrDefault(p.modname, -1)
  if existingNode == -1:
    #echo "NIFLING ", p.nimFile, " -> ", c.config.parsedFile(p)
    execNifler c, p
    var imported = Node(files: @[p], id: c.nodes.len, parent: current.id, isSystem: true)
    c.nodes.add imported
    c.processedModules[p.modname] = imported.id
    traverseDeps c, p, imported
    existingNode = imported.id
  current.deps.add existingNode

proc importPluginImports(c: var DepContext; src: string; current: Node) =
  ## See `semos.pluginProgramImports`; `semimport.importPluginImports` records
  ## the same modules for the backend.
  let oldInPluginImports = c.inPluginImports
  c.inPluginImports = true # a plugin may import the module that declares it
  for path in pluginProgramImports(src, c.config):
    importSingleFile c, path, NoLineInfo, current, false
  c.inPluginImports = oldInPluginImports

proc readDependencies(depsFile: string; files: var seq[string]; role: var SemmedRole;
                      key: var string) =
  ## Adds the files of the `(dependency …)` tree in `depsFile` to `files`, sets
  ## `role` from its `(ismainmodule …)` entry and `key` from its
  ## `(optionkey …)` entry.
  var buf = loadDepsFile(depsFile)
  var n = beginRead(buf)
  if n.isTagLit and globalTags.tags[n.cursorTagId] == "stmts":
    n.into:
      while n.hasMore:
        if n.cursorTagId == TagId(DependencyIdx):
          n.into:
            while n.hasMore:
              assert n.isStringLit
              files.add pool.strings[n.strId]
              inc n
        elif n.cursorTagId == TagId(IsmainmoduleX):
          n.into:
            role = if n.cursorTagId == TagId(TrueX): SemmedAsMain else: SemmedAsLib
            skip n
        elif n.cursorTagId == TagId(OptionkeyIdx):
          n.into:
            if n.isStringLit: key = pool.strings[n.strId]
            skip n
        else:
          skip n

proc readDependencies(depsFile: string; files: var seq[string]) =
  var role = RoleIrrelevant
  var key = ""
  readDependencies depsFile, files, role, key

proc reportWarnings(config: NifConfig; depsFile: string; r: var Reporter) =
  var buf = loadDepsFile(depsFile)
  var n = beginRead(buf)
  if n.isTagLit and globalTags.tags[n.cursorTagId] == "stmts":
    n.into:
      while n.hasMore:
        if n.cursorTagId == TagId(WarningIdx):
          let pos = infoToStr(n.info)
          n.into:
            let kind = parseWarningKind(pool.strings[n.strId])
            inc n
            let msg = pool.strings[n.strId] & " [" & $kind & "]"
            inc n
            if kind in config.warningsOff: discard
            elif kind in config.warningsAsErrors: r.error pos, msg
            else: r.warn pos, msg
        else:
          skip n

proc reportWarnings(c: DepContext) =
  ## Prints the warnings nimsem recorded for the program's modules, whether
  ## this build checked them or reuses what an earlier one left. Imports come
  ## before their importers. The nested build of a compile-time evaluation
  ## prints none: its modules are the program's, whose own build does.
  if c.config.evaluating.len > 0: return
  var r = Reporter(verbosity: 2, noColors: not useColors())
  for i in countdown(c.nodes.len-1, 0):
    let v = c.nodes[i]
    if v.plugin.len > 0: continue
    for k in 0 ..< v.files.len:
      # the other files are included ones, which have no output of their own
      if k == 0 or k in v.cyclicFiles:
        let f = c.config.deps2File(v.files[k])
        if semos.fileExists(f): reportWarnings c.config, f, r
  if r.errors > 0: quit 1

proc writeDepFile(c: DepContext; depFile: string) =
  ## `--depfile`: the source files of the program, includes among them.
  var buf = createTokenBuf(c.nodes.len * 2 + 4)
  buf.buildTree StmtsS, NoLineInfo:
    buf.buildTree TagId(DependencyIdx), NoLineInfo:
      var seen = initHashSet[string]()
      for v in c.nodes:
        if v.plugin.len > 0: continue
        for i in 0 ..< v.files.len:
          let f = v.files[i].nimFile
          if not f.endsWith(".nif") and not seen.containsOrIncl(f):
            buf.addStrLit toAbsolutePath(f)
  onRaiseQuit writeFile(buf, depFile)

proc processFileDeps(c: var DepContext; p: FilePair; current: Node) =
  ## Reads the `(dependency …)` list out of the `.s.deps.nif` the previous
  ## build's nimsem wrote (nim-lang/nimony#1378). The classic depfile pattern:
  ## the first build has nothing to read and runs regardless, every later one
  ## is exact. Nothing else in that file is looked at: its imports are last
  ## build's, and the caller has just read the current ones from nifler.
  let depsFile = c.config.deps2File(p)
  if semos.fileExists(depsFile):
    current.semmedRecorded = true
    readDependencies depsFile, current.fileDeps, current.semmedRole, current.semmedKey

proc traverseDeps(c: var DepContext; p: FilePair; current: Node) =
  let depsFile: string
  if not c.isGeneratingFinal:
    execNifler c, p
    depsFile = c.config.depsFile(p, c.cmd == DoDoc)
    processFileDeps c, p, current
  else:
    depsFile = c.config.deps2File(p)

  var buf = loadDepsFile(depsFile)
  processDeps c, beginRead(buf), current
  if {SkipSystem, IsSystem} * c.moduleFlags == {} and not current.isSystem:
    importSystem c, current

proc propagatePlugins(c: var DepContext) =
  ## A plugin declared in module A runs whenever a module importing A is
  ## semchecked (a `.plugin` template of A expands at its call site in B), so
  ## a nimsem run needs the plugins of its whole import closure. A fixpoint
  ## over `deps` rather than a DFS: cyclic modules make the graph a general
  ## digraph and it is small.
  var changed = true
  while changed:
    changed = false
    for v in c.nodes:
      for i in 0 ..< v.deps.len:
        let d = v.deps[i]
        if d == v.id: continue   # never iterate a set while growing it
        # `uncheckedBorrow`: the guard above is what keeps `v.plugins` from being the set
        # iterated here, which the borrow checker cannot see through the refs
        for p in uncheckedBorrow(c.nodes[d].plugins):
          if not v.plugins.containsOrIncl(p):
            changed = true

proc rootPath(c: DepContext): string =
  # XXX: Relative paths in build files are relative to current working directory, not the location of the build file.
  result = absoluteParentDir(c.rootNode.files[0].nimFile)
  result = onRaiseQuit relativePath(result, onRaiseQuit os.getCurrentDir())

proc sharedObjDir(config: NifConfig): string =
  ## Cross-project cache for object files produced from `{.compile.}` pragmas
  ## (e.g. `vendor/mimalloc/src/static.c`). Compiling such a TU once and reusing
  ## the .o across nimcaches saves ~4-5 s per cold build on Windows; the object
  ## names are keyed so that differently compiled TUs never share one. Under
  ## `--stdcache`'s root when one is given, as the stdlib's caches are.
  result = (if config.stdcacheRoot.len > 0: config.stdcacheRoot
            else: getCacheDir("nimony")) / "nimcache_static"

proc sharedObjFile(config: NifConfig; cfile: CFile; ccKey: string): string =
  ## The object of a `.compile`d source. The shared cache outlives any one
  ## project, so the name carries a hash of everything that shapes the object:
  ## the absolute source path (two `util.c` in different directories), the
  ## pragma's flags and the `cc` command line (`ccKey`: compiler, target, opt
  ## level, `passC`). The same source compiled the same way is still shared.
  let key = toAbsolutePath(cfile.name) & "\0" & cfile.customArgs & "\0" & ccKey
  sharedObjDir(config) / cfile.objStem & "_" & uhashBase36(key) & ".o"

proc emitFrontendArgs(b: var Builder; config: NifConfig; commandLineArgs: seq[string]; nimcache: string) =
  ## Emit the shared `--base:` plus the forwarded `commandLineArgs` for a
  ## frontend tool command (`nimsem`/`idetools`), de-duplicating as we go.
  ## `--base:` is always written explicitly from `baseDir`, so any `--base:`
  ## already present in `commandLineArgs` is dropped, and other exact-duplicate
  ## args are collapsed. This matters for the nested sub-compiles that
  ## compile-time evaluation spawns (`semos.runProgram`,
  ## `macro_plugin`): those thread the outer `--base:`/`--nimcache:` back in via
  ## `commandLineArgs`, which would otherwise emit `--base:X --base:X …
  ## --nimcache:X … --nimcache:X` — an argv that no longer matches the outer
  ## build's command for the same module.
  ##
  ## The nimcache is `nimcache`, whatever `commandLineArgs` says: the stdlib's
  ## part of the graph runs in the stdlib cache. Every part learns where that
  ## is (`--stdcachedir`), and under which root the sub-builds' are (`--stdcache`).
  var seen: seq[string] = @[]
  if config.baseDir.len > 0:
    let baseArg = "--base:" & config.baseDir
    b.addStrLit baseArg
    seen.add baseArg
  for arg in commandLineArgs:
    if not arg.startsWith("--base:") and
        not arg.startsWith("--nimcache:") and arg notin seen:
      b.addStrLit arg
      seen.add arg
  b.addStrLit "--nimcache:" & nimcache
  if config.stdcachePath.len > 0:
    b.addStrLit "--stdcachedir:" & config.stdcachePath
  if config.stdcacheRoot.len > 0:
    b.addStrLit "--stdcache:" & config.stdcacheRoot

proc defineNiflerCmd(b: var Builder; nifler: string; preserveDocs = false; shared = false;
                     name = "nifler") =
  ## `shared`: for files whose `.p.nif` keep absolute paths, the stdlib's and
  ## a stdlib plugin's root (`semos.parserFlags`), the same command
  ## `execNifler` runs.
  b.withTree "cmd":
    b.addSymbolDef name
    b.addStrLit nifler
    for flag in parserFlags(shared):
      b.addStrLit flag
    if preserveDocs:
      b.addStrLit "--docs"
    b.addStrLit "parse"
    b.addKeyw "input"
    b.addKeyw "output"

proc defineHexerCmds(b: var Builder; hexer: string; bits: int; bigEndian: bool;
                     targetOS: Os; checkFlags: string; native, cycles: bool;
                     crt = false; stdcache = "") =
  let cpuFlag = if bigEndian: "--cpu:be" else: "--cpu:le"
  b.withTree "cmd":
    b.addSymbolDef "hexer"
    b.addStrLit hexer
    b.addStrLit "c"
    b.addStrLit "--bits:" & $bits
    b.addStrLit cpuFlag
    # `genMainProc` shapes the entry point per OS: a Windows process receives
    # no argc/argv/envp, so `main` takes none there.
    b.addStrLit "--os:" & $targetOS
    if native: b.addStrLit "--native"
    # A native program linked with libc: `main` returns to crt (see `linuxLibc`).
    if crt: b.addStrLit "--crt"
    if cycles: b.addStrLit "--cycles"
    if stdcache.len > 0: b.addStrLit "--stdcachedir:" & stdcache
    # Forward the active check modes so nifcgen injects only the requested
    # runtime checks (e.g. `--boundchecks:off` ⇒ no `nimUcheckB` in `(at …)`).
    # A bare `--flags` means "no checks" (e.g. `-d:danger`): with a trailing
    # `--flags:` parseopt would consume the next argument as its value.
    b.addStrLit (if checkFlags.len > 0: "--flags:" & checkFlags else: "--flags")
    b.addKeyw "args"
    b.withTree "input":
      b.addIntLit 0

  b.withTree "cmd":
    b.addSymbolDef "dce"
    b.addStrLit hexer
    b.addStrLit "d"
    b.addStrLit "--bits:" & $bits
    b.addStrLit cpuFlag
    b.addKeyw "args"
    b.withTree "input":
      b.addIntLit 0
      b.addIntLit -1  # all inputs

  # Split DCE: liveness phase (single, fast) + per-module emit (parallel).
  # `dceLive` reads the analysis section out of every module's `.x.nif`,
  # computes the global live set + generic-resolve table, and writes one
  # `<M>.live.nif` per module.
  b.withTree "cmd":
    b.addSymbolDef "dceLive"
    b.addStrLit hexer
    b.addStrLit "dl"
    b.addStrLit "--bits:" & $bits
    b.addStrLit cpuFlag
    b.addKeyw "args"
    b.withTree "input":
      b.addIntLit 0
      b.addIntLit -1
    # No `(output …)`: `--outdir:DIR` names where the outputs go, so none of
    # them reaches argv. They are still declared on the node, which is what
    # gives `dag.nameToId` the edge from each `dceEmit` to this one.

  # `dceEmit` rewrites one .x.nif into .c.nif using that module's own .live.nif.
  # Independent across modules, so nifmake can run them in parallel.
  # Output path is derived from `--outdir` + input modname (mirrors how
  # `shoggoth c` derives outputs), so no explicit output slot here.
  b.withTree "cmd":
    b.addSymbolDef "dceEmit"
    b.addStrLit hexer
    b.addStrLit "de"
    b.addStrLit "--bits:" & $bits
    b.addStrLit cpuFlag
    b.addKeyw "args"
    b.withTree "input":
      b.addIntLit 0  # M.x.nif
      b.addIntLit 1  # M.live.nif

proc generateDocBuildFile(c: DepContext): string =
  ## Doc backend: each per-module `dagon module` rule produces both a `.html`
  ## and a `.docidx` sidecar; the trailing `dagon link` task gathers all the
  ## sidecars into the global `theindex.html`. The HTML lands at a friendly
  ## directory-mirrored path (`htmldocs/std/system.html` etc.); the `.docidx`
  ## stays under nimcache to avoid user-visible churn.
  result = c.config.nifcachePath / c.rootNode.files[0].modname & ".doc.build.nif"
  var b = nifbuilder.open(result)
  defer: b.close()

  # Slash-normalise so the build file (and the args we pass to dagon) is
  # byte-identical across OSes. `deriveRelpath` does prefix matching on
  # roots, so callers downstream must agree on the separator.
  let projectRoot = toUnixPath(absoluteParentDir(c.rootNode.files[0].nimFile))
  let stdlibRoot = toUnixPath(stdlibDir())
  let rootFlags = "--projectRoot:" & projectRoot & " --stdlibRoot:" & stdlibRoot

  b.addHeader()
  b.withTree "stmts":
    let dagon = findTool("dagon")

    let outdir = docOutDir(c.config)
    b.withTree "cmd":
      b.addSymbolDef "dagon"
      b.addStrLit dagon
      b.addStrLit "--projectRoot:" & projectRoot
      b.addStrLit "--stdlibRoot:" & stdlibRoot
      b.addStrLit "--outdir:" & outdir
      b.addStrLit "module"
      b.addKeyw "args"

    b.withTree "cmd":
      b.addSymbolDef "doclink"
      b.addStrLit dagon
      b.addStrLit "--projectRoot:" & projectRoot
      b.addStrLit "--stdlibRoot:" & stdlibRoot
      b.addStrLit "--outdir:" & outdir
      b.addStrLit "link"
      b.addKeyw "args"

    for v in c.nodes:
      if v.plugin.len > 0: continue
      let semFile = c.config.semmedFile(v.files[0], v.plugin, preserveDocs = true)
      let htmlOut = c.config.docFile(v.files[0], projectRoot, stdlibRoot)
      let idxOut = c.config.docIdxFile(v.files[0])
      b.withTree "do":
        b.addIdent "dagon"
        b.withTree "args":
          b.addStrLit semFile
          b.addStrLit htmlOut
          b.addStrLit idxOut
        b.withTree "input":
          b.addStrLit semFile
        b.withTree "output":
          b.addStrLit htmlOut
        b.withTree "output":
          b.addStrLit idxOut

    let indexOut = c.config.indexHtmlFile()
    b.withTree "do":
      b.addIdent "doclink"
      b.withTree "args":
        b.addStrLit indexOut
        for v in c.nodes:
          if v.plugin.len > 0: continue
          b.addStrLit c.config.docIdxFile(v.files[0])
      for v in c.nodes:
        if v.plugin.len > 0: continue
        b.withTree "input":
          b.addStrLit c.config.docIdxFile(v.files[0])
      b.withTree "output":
        b.addStrLit indexOut
  discard rootFlags  # silence unused warning if logging is later removed

proc wantTool(name, src, builder, nifcachePath: string;
              toolExe, toolBuild, toolBuilderCmd, builderCmdName: var Table[string, string]) =
  ## Register a backend tool (a routing tool or a custom linker) for build/command
  ## emission: reuse a prebuilt `bin/` copy if present, else compile it from
  ## source on demand. Mutates the shared tables `generateFinalBuildFile` walks to
  ## emit the builder commands, routing commands, and tool-build nodes.
  if toolExe.hasKey(name): return
  let found = findTool(name)
  if semos.fileExists(found):
    toolExe[name] = found                      # prebuilt / known -> use as-is
  else:
    toolExe[name] = nifcachePath / name.addFileExt(ExeExt)
    toolBuild[name] = src
    toolBuilderCmd[name] = builder
    if not builderCmdName.hasKey(builder):
      builderCmdName[builder] = "builderCmd" & $builderCmdName.len

type
  ManifestFile = object
    ## One `(file …)` entry of the link manifest. `flags` are link flags scoped to
    ## this file (from a `.build` module's 4th slot), passed to the linker next to
    ## it — distinct from the manifest's global `(flags …)` (`passL`).
    path: string
    kind: string          ## "obj" | "artifact"
    flags: seq[string]

proc writeLinkManifest(path, exe, apptype, linker: string;
                       files: seq[ManifestFile]; flags: seq[string]): string =
  ## Write the manifest NIF a linker (the default `niflink`, or a `{.bundle.}`
  ## tool) consumes: every project artifact (objects + routed backend outputs)
  ## with optional per-file link flags, the app-type, and the global link flags.
  ## The linker reads this and links/bundles/filters as it sees fit (e.g. link the
  ## `obj`s, embed or ignore the backend `artifact`s).
  ##
  ## Written only when it changed: the manifest is written by the driver before
  ## the graph runs, not by a node, so to nifmake it is a source, an input of
  ## the link node. Rewriting it with a fresh mtime on every `nimony c` would
  ## re-fire the link even on a no-op build.
  var b = nifbuilder.open(path, writeMode = OnlyIfChanged)
  b.addHeader()
  b.withTree "link":
    b.withTree "apptype":
      b.addStrLit apptype
    if linker.len > 0:
      b.withTree "linker":
        b.addStrLit linker
    b.withTree "output":
      b.addStrLit exe
    for f in files:
      b.withTree "file":
        b.addStrLit f.path
        b.withTree "kind":
          b.addStrLit f.kind
        if f.flags.len > 0:
          b.withTree "flags":
            for fl in f.flags:
              b.addStrLit fl
    if flags.len > 0:
      b.withTree "flags":
        for f in flags:
          b.addStrLit f
  b.close()
  result = path

proc addInlineSourceInputs(b: var Builder; optimized: bool) =
  ## Declare the Leng interface of every module in the program as an input of
  ## a `lengc` or `arkham` node, written as the one phase reference
  ## `(inputsof <cmd> ".idx.nif")` rather than N filenames per node.
  ##
  ## Both resolve a foreign symbol by loading the module that *defines* it, on
  ## demand, and `lengc` emits imported `.inline` bodies out of it. The defining
  ## module is not restricted to this module's imports. A long string literal
  ## is deduplicated across the whole program by content hash and emitted once,
  ## in whichever module got there first, so any module can carry a reference
  ## like `strlit.0.I16690852185662743073.lifwoge6a` to a literal owned by a
  ## module it does not import at any depth -- measured: `system` referencing a
  ## literal owned by `hexer/lifter`. The owner is decided by emission order,
  ## not by the import graph, so it cannot be predicted from a module's `deps`.
  ##
  ## Hence the whole module list. Naming only the direct imports under-states
  ## the input set in both directions that matter: ordering, since nifmake
  ## starts a node as soon as its own declared inputs are done -- `lengc` on
  ## `system` then races the `optimize` node that writes `lifter`'s Leng file --
  ## and FRESHNESS, since without the edge a changed callee body leaves this
  ## node's output untouched and the splice inside it stale
  ## (nim-lang/nimony#1897).
  ##
  ## The interface file (`lengiface`) next to each Leng file changes only when
  ## something these tools read from another module changes, so a changed
  ## non-inline proc body re-runs its own module's codegen and nothing else.
  ##
  ## `optimized` picks which phase produces that Leng file. Under the optimizer
  ## the whole module set switches to `.oc.nif` together -- exactly as
  ## `wholeProgInput` does for jorogumo -- so `lengc` and `arkham` wait on
  ## `optimize`.
  ##
  ## Only input[0] reaches the tool's command line, so the extra inputs cost
  ## nothing but the ordering and the freshness check.
  b.withTree "inputsof":
    if optimized:
      b.addIdent "optimize"
      b.addStrLit ".oc.idx.nif"
    else:
      b.addIdent "dceEmit"
      b.addStrLit ".c.idx.nif"

func moduleLiveFile(backendDir: string; n: Node): string =
  ## Where `dceLive` writes one module's live set, and the input
  ## that module's `dceEmit` reads it from.
  backendDir / n.files[0].modname & ".live.nif"

func moduleHexedFile(c: DepContext; backendDir: string; i: int; n: Node): string =
  ## The `.x.nif` hexer wrote for this module. The root module's is
  ## main-specific (hexer runs it with `--isMain`), every other one is shared
  ## by all main modules built with this backend.
  if i == 0: backendDir / n.files[0].modname & ".x.nif"
  else: c.config.hexedFile(n.files[0])

func hasStdNodes(c: DepContext): bool =
  result = false
  for v in c.nodes:
    if v.files[0].std: return true

proc writeStdBuildFile(c: DepContext; content: string): string =
  ## A build file of the stdlib cache, named by its content: concurrent builds
  ## that need the same part of the stdlib write the same file, and ones that
  ## need different parts never write the same one.
  result = c.config.stdcachePath / uhashBase36(content) & ".build.nif"
  if not semos.fileExists(result):
    onRaiseQuit createDir(path(result.parentDir))
    let tmp = atomicTempPath(result)
    vfsWrite(tmp, content)
    publishShared tmp, result

proc checkStamp(x: string): string =
  ## `check --fullCheck` writes this instead of the module's `.x.nif`, which `c` must
  ## not mistake for a finished module.
  assert x.endsWith(".x.nif")
  result = x[0 ..< x.len - ".x.nif".len] & ".chk.nif"

proc emitHexerNode(c: DepContext; b: var Builder; v: Node; isMain: bool; backendDir: string;
                   check = false) =
  ## For the root module the output is main-specific so that its --isMain
  ## version does not overwrite the shared .x.nif that other compilations
  ## produce when this module is a non-main dependency.
  b.withTree "do":
    b.addIdent "hexer"
    if check:
      b.withTree "args":
        b.addStrLit "--check"
    if isMain:
      b.withTree "args":
        b.addStrLit "--isMain"
      b.withTree "args":
        b.addStrLit "--app:" & $c.config.appType
      b.withTree "args":
        b.addStrLit "--outdir:" & backendDir
    else:
      b.withTree "args":
        b.addStrLit "--outdir:" & c.config.hexedOutDir(v.files[0])
    b.withTree "input":
      b.addStrLit c.config.semmedFile(v.files[0], v.plugin)
    b.withTree "input":
      b.addStrLit findTool("shoggoth")
    # Cross-module hexer dep: imports' `.s.idx.nif` carries both the
    # interface checksum and inline-proc body hashes (see
    # `processForChecksum`'s inline path). Listing imports' `.s.idx.nif`
    # — and *not* the bulkier `.s.nif` — gives finer-grained incremental:
    # a non-inline private body change in import A keeps A's
    # `.s.idx.nif` byte-identical (mtime preserved), so B's hexer
    # doesn't rerun. Same-module `.s.idx.nif` is intentionally omitted
    # — hexer reads its own embedded index out of `.s.nif`.
    var seenImports = initHashSet[string]()
    for i in 0 ..< v.deps.len:
      let depIdx = v.deps[i]
      let idxFile = c.config.indexFile(c.nodes[depIdx].files[0], c.nodes[depIdx].plugin)
      if not seenImports.containsOrIncl(idxFile):
        b.withTree "input":
          b.addStrLit idxFile
    let outFile = if isMain: backendDir / v.files[0].modname & ".x.nif"
                  else: c.config.hexedFile(v.files[0])
    b.withTree "output":
      b.addStrLit(if check: checkStamp(outFile) else: outFile)

func linuxLibc(c: DepContext): bool =
  ## On Linux `-d:useLibc` makes a native program a libc program (see
  ## `nimony.nim`), which the system linker finishes even without foreign objects.
  ## Without it the runtime is freestanding: its threads are raw `clone`s that point
  ## the thread pointer at nifasm's own TLS block, which cannot coexist with libc's.
  c.config.backend == backendNative and c.config.targetOS == osLinux and
    c.config.isDefined("useLibc")

proc defineHexerCmds(c: DepContext; b: var Builder) =
  defineHexerCmds(b, findTool("shoggoth"), c.config.bits,
                  platform.CpuInfos[c.config.targetCPU].endian == bigEndian,
                  c.config.targetOS, c.config.checkFlags, c.config.backend == backendNative,
                  c.config.cycles, crt = c.linuxLibc, stdcache = c.config.stdcachePath)

proc generateStdBackendBuildFile(c: DepContext): string =
  ## The stdlib's `.x.nif`, built in `stdBackendDir` before the backend's own
  ## build file runs, which then only reads them.
  var b = nifbuilder.open(8000)
  b.addHeader()
  b.withTree "stmts":
    defineHexerCmds(c, b)
    for v in c.nodes:
      if v.files[0].std:
        emitHexerNode(c, b, v, false, "")
  result = writeStdBuildFile(c, b.extract())

proc generateCheckBuildFile(c: DepContext): string =
  ## What `nimony check --fullCheck` runs after the frontend: hexer over the project's own
  ## modules, so that `check` reports what `c` reports before it calls a C
  ## compiler. The stdlib's modules are not run: their errors are not the
  ## project's, and they are built by `generateStdBackendBuildFile`.
  result = c.config.nifcachePath / c.config.backendTag / c.rootNode.files[0].modname & ".check.build.nif"
  var b = nifbuilder.open(result)
  defer: b.close()
  let backendDir = c.config.nifcachePath / c.config.backendDirName(c.rootNode.files[0])
  b.addHeader()
  b.withTree "stmts":
    defineHexerCmds(c, b)
    for i in 0 ..< c.nodes.len:
      let v = c.nodes[i]
      if i == 0 or not v.files[0].std:
        emitHexerNode(c, b, v, i == 0, backendDir, check = true)

proc generateFinalBuildFile(c: DepContext; commandLineArgsLengc: seq[string]; passC, passL: string): string =
  result = c.config.nifcachePath / c.config.backendTag / c.rootNode.files[0].modname & ".final.build.nif"
  var b = nifbuilder.open(result)
  defer: b.close()

  b.addHeader()
  b.withTree "stmts":
    # Command definitions
    let lengc = findTool("lengc")
    # hexer and the optimizer are one binary: `shoggoth`.
    let shoggoth = findTool("shoggoth")
    # The experimental Shoggoth optimizer runs only when optimization is
    # actually requested (`--opt:speed` / `--opt:size`); default/debug builds
    # are byte-for-byte unaffected.
    let wasm = c.config.backend == backendWasm
    let js = c.config.backend == backendJs
    # "Whole program" is the shape wasm and JS share: one tool is both codegen and
    # linker, it reads the main module's `.c.nif` and pulls every dependent
    # module from disk through the embedded index, and there is exactly one
    # command for it, running once, with only input[0] on its command line.
    # No per-module codegen command, no object files, no link step.
    let wholeProgram = wasm or js
    # A single binary for both: jorogumo is the web back end, and its first argument
    # picks the renderer (`j` JavaScript, `w` wasm32). Everything up to the web
    # IR is the same code generator, so a target is a word on the command line,
    # not a second tool to build, pin and keep in step.
    let wholeProgTool = "jorogumo"
    var webRenderer = "j"
    if wasm: webRenderer = "w"
    let useOptimizer = c.config.optLevel in {optSpeed, optSize}
    let native = c.config.backend == backendNative
    # A native program that uses the `.compile`/`{.build…}` pragma (in any module)
    # is finished by the system linker, so nifasm's relocatable object can be
    # combined with the foreign `.o`s (e.g. Objective-C) and any frameworks. Plain
    # native programs keep the static, libc-free "nifasm is the linker" path.
    # (Written as plain `var`s rather than `and`/`if`-expression `let`s: the
    # self-hosted compiler's initialization analysis can't yet prove the temp
    # such expressions lower to is always assigned.)
    var nativeSysLink = false
    if native and (c.toBuild.len > 0 or c.linkFiles.len > 0): nativeSysLink = true
    let linuxLibc = c.linuxLibc
    if linuxLibc: nativeSysLink = true
    if nativeSysLink and native and c.config.targetOS == osLinux and not linuxLibc:
      quit "`nimony n` links foreign objects (`.compile`/`.link`) through the " &
           "system linker, together with libc; build with `-d:useLibc`"
    # The foreign objects and frameworks need a real driver; clang knows how to
    # compile `.m`/`.c`, pull in libobjc, resolve `-framework`, and supply the crt.
    var sysLinker = c.config.linker
    if sysLinker.len == 0: sysLinker = "clang"
    if wholeProgram:
      b.withTree "cmd":
        b.addSymbolDef wholeProgTool
        b.addStrLit findTool(wholeProgTool)
        b.addStrLit webRenderer
        for fact in platformFacts(c.config):
          b.addStrLit "--plat:" & fact
        # The browser host has no Node `fs`/`process`; the JS renderer drops
        # that face and lands the export surface on globalThis.NIF. The wasm
        # renderer has no such mode — a wasm module never had that face to
        # begin with — so this is JS-only and jorogumo rejects it under `w`.
        if js and c.config.jsBrowser:
          b.addStrLit "--target:browser"
        # Wasm-only like the browser flag above: jorogumo's JS renderer has
        # no host-import mode and no `dbg$` exports.
        if wasm and c.config.hostImports:
          b.addStrLit "--host-imports"
        if wasm and c.config.exportAll:
          b.addStrLit "--export-all"
        b.withTree "output":
          b.addStrLit "-o:"
        b.withTree "input":
          b.addIntLit 0
          b.addIntLit 0
    elif native:
      # Native backend: arkham (Leng -> typed asm-NIF) replaces lengc. Output is
      # passed as the single token `-o:<path>` (the colon form; `addFilename`
      # concatenates the `-o:` prefix directly onto the output path).
      b.withTree "cmd":
        b.addSymbolDef "arkham"
        b.addStrLit findTool("arkham")
        # Forward the target verbatim — arkham speaks the same platform symbols
        # and errors on an unsupported combination (no silent host fallback).
        # An `--os:PATH` kernel is none arkham knows either: to it the program
        # is a freestanding ELF whose OS module supplies the entry hooks.
        b.addStrLit "--os:" & (if c.config.osModule.len > 0: "freestanding"
                               else: $c.config.targetOS)
        b.addStrLit "--cpu:" & $c.config.targetCPU
        # The platform facts `(defined "a" ...)` is folded with: every platform name
        # `defined()` holds for (`posix`, `bsd`, ...), as the frontend knows them.
        for fact in platformFacts(c.config):
          b.addStrLit "--plat:" & fact
        # Target CPU extensions: projected to `-d:` defines by the driver
        # (compileProgram), and forwarded here so arkham's machine model
        # gains the same capabilities the front end gated on.
        for kind in succ(low(CpuExtension))..high(CpuExtension):
          if c.config.isDefined(cpuExtensionDefine(kind)):
            b.addStrLit "--cpuExtension:" & $kind
        # The board, when one was given. A bare-metal image has no OS to ask how
        # much RAM it may have, so the layout file is that answer — and arkham
        # forwards it into the asm-NIF so nifasm places segments from the same
        # description rather than reading the file a second time.
        if c.config.layoutFile.len > 0:
          b.addStrLit "--layout:" & c.config.layoutFile
        # Linked with libc by the system linker: crt's `_start` calls the entry,
        # and every `importc` is libc's (see `linuxLibc` above).
        if linuxLibc:
          b.addStrLit "--crt"
        b.withTree "output":
          b.addStrLit "-o:"
        b.addKeyw "input"
    else:
      # Command for lengc (code generation)
      b.withTree "cmd":
        b.addSymbolDef "lengc"
        b.addStrLit lengc
        b.addStrLit $c.config.backend
        b.addStrLit "--compileOnly"
        b.addStrLit "--bits:" & $c.config.bits
        for fact in platformFacts(c.config):
          b.addStrLit "--plat:" & fact
        b.addKeyw "args"
        for arg in commandLineArgsLengc:
          b.addStrLit arg
        b.addKeyw "input"

    # Command for the tree optimizer: `shoggoth opt <input.c.nif> <output.oc.nif>`.
    if useOptimizer:
      b.withTree "cmd":
        b.addSymbolDef "optimize"
        b.addStrLit shoggoth
        b.addStrLit "opt"
        let cpuName = $c.config.targetCPU
        # what the passes may assume about addressing (`Target.scaledIndex`)
        b.addStrLit "--cpu:" & cpuName
        b.addStrLit "--bits:" & $platform.CpuInfos[c.config.targetCPU].intSize
        if native and cpuName in ["arm64", "amd64"]:
          # Only the native back ends lower the vectorizer's (instr ...) rows:
          # AdvSIMD on AArch64, SSE2 or AVX2 on x86-64. Both x86 variants share
          # a backend directory, so addBackendKey records the extension sets.
          # Spelled with a plain local rather than an `if` expression: nimony
          # compiles this file, and its initialization analysis cannot prove a
          # temp bound by a branch expression is initialized here.
          var vecFlag = "--vectorize"
          if cpuName == "amd64":
            vecFlag = "--vectorize:sse"
            if ceAvx2 in c.config.cpuExtensions and
               ceFma in c.config.cpuExtensions:
              vecFlag = "--vectorize:avx2"
          b.addStrLit vecFlag
        if cpuName == "avr":
          # arkham's AVR emitter has no lowering for the `zeroMemIns` row (nor for a
          # call to C's `memset`), so the fill-loop recognizer stays off there.
          b.addStrLit "--no-mem-intrinsics"
        elif native:
          # Merge adjacent constant field stores into wider ones. arkham only:
          # it does not reorder memory accesses by type, which a C compiler
          # with strict aliasing does — there the merged `uint16` store over
          # two `uint8` fields is undefined behavior.
          b.addStrLit "--merge-stores:" & $c.config.bits
        b.addKeyw "input"
        b.addKeyw "output"

    # Command for hexer
    defineHexerCmds(c, b)

    # Command for C/LLVM compiler (object files). The fixed part of its command
    # line is collected in `ccArgs` first: besides being emitted, it keys the
    # names of the shared `.compile` objects (see `sharedObjFile`).
    var ccArgs: seq[string] = @[]
    block:
      var ccProgram = c.config.cc
      if c.config.backend == backendLLVM:
        ccProgram = "clang"
      elif nativeSysLink:
        # Compiles the `.compile`d TUs (e.g. Objective-C `.m`); same driver
        # that links them, so the toolchain/ABI matches.
        ccProgram = sysLinker
      ccArgs.add ccProgram
      for flag in targetDriverFlags(c.config):
        ccArgs.add flag
      ccArgs.add "-c"
      # Suppress visibility-attribute warnings from mimalloc etc. (GCC/Clang)
      ccArgs.add "-Wno-attributes"
      # Signed overflow wraps (doc/language.md "Signed overflow"); without
      # this the C compiler may assume it never happens, which is what the
      # prover must not be contradicted by.
      ccArgs.add "-fwrapv"
      # Nimony's float operations report through IEEE 754 values, never through
      # `errno`, so nothing can observe what math-errno buys. Without this flag
      # `__builtin_sqrt` (the `Sqrt` intrinsic) keeps a libm call for a
      # negative operand — an extra branch, and a libm dependency the
      # raw-syscall stdlib does not otherwise have.
      ccArgs.add "-fno-math-errno"
      # gcc-14 on arm64/Linux emits a stringop-overflow false positive
      # ("writing 8 bytes into a region of size 0 ... destination object is
      # likely at address zero") from inlined refcount updates on paths the
      # optimizer itself proved unreachable. Same policy as #2168: silence
      # GCC's overreach instead of contorting the codegen. Real GCC only:
      # clang has no such warning name and would spam
      # `-Wunknown-warning-option` into every tracked test output — and on
      # macOS and Android `gcc` is commonly clang, so gate on the target OS
      # as well.
      if extractCCKey(ccProgram) != "clang" and
          c.config.targetOS notin {osMacosx, osIos, osAndroid}:
        ccArgs.add "-Wno-stringop-overflow"
      # Note on TLS for clang/Windows: clang emits native PE TLS by default,
      # which is what we want — `__thread` access compiles to a single
      # `gs:0x58` load instead of a `__emutls_get_address` call. ld.bfd
      # (mingw-w64's default linker) mishandles this and produces binaries
      # that segfault on first TLS access; we paper over that at link time
      # by switching to LLD, see the link cmd below. No `-femulated-tls`
      # here.
      # Add -fPIC for shared libraries
      if c.config.appType == appLib:
        ccArgs.add "-fPIC"
      # Optimization level. Even the default ("debug") gets -O1: in
      # practice it produces code that's just as easy to step through
      # as -O0, while letting the C compiler skip the truly silly
      # codegen patterns (per-statement spills, dead stores, etc.).
      case c.config.optLevel
      of optDebug: ccArgs.add "-O1"
      of optNone:  ccArgs.add "-O0"
      of optSize:  ccArgs.add "-Os"
      of optSpeed: ccArgs.add "-O3"
      # Derived `-march`/feature toggles from the target's cpuExtensions:
      # the extensions are the source of truth, emitted BEFORE passC so an
      # explicit `-march` there still overrides (the last `-march` wins).
      # The psABI level is derived, never stored: the highest preset whose
      # member kinds are all in the extension set (named as a preset or
      # spelled out primitively - either way the set is the truth).
      if CpuPresets[cpX86_64v4] <= c.config.cpuExtensions:
        ccArgs.add "-march=x86-64-v4"
      elif CpuPresets[cpX86_64v3] <= c.config.cpuExtensions:
        ccArgs.add "-march=x86-64-v3"
      elif CpuPresets[cpX86_64v2] <= c.config.cpuExtensions:
        ccArgs.add "-march=x86-64-v2"
      if c.config.targetCPU in {cpuAmd64, cpuI386}:
        for kind in c.config.cpuExtensions:
          ccArgs.add "-m" & $kind
      elif c.config.targetCPU in {cpuRiscV32, cpuRiscV64}:
        var march = if c.config.targetCPU == cpuRiscV32: "-march=rv32imafdc"
                    else: "-march=rv64imafdc"
        var anyRiscvExt = false
        for kind in succ(low(CpuExtension))..high(CpuExtension):
          if kind in c.config.cpuExtensions and
             kind in CpuInfos[c.config.targetCPU].extensions:
            march.add "_" & $kind
            anyRiscvExt = true
        if anyRiscvExt: ccArgs.add march
      if passC.len > 0:
        for arg in passC.split(' '):
          if arg.len > 0:
            ccArgs.add arg
      for i in c.passC:
        ccArgs.add i
      if c.config.backend == backendC:
        ccArgs.add "-I" & rootPath(c)
    b.withTree "cmd":
      b.addSymbolDef "cc"
      for a in ccArgs:
        b.addStrLit a
      b.addKeyw "args"
      b.addKeyw "input"
      b.addStrLit "-o"
      b.addKeyw "output"
      b.withTree "output":
        b.addStrLit "-MF"
        b.addIntLit 1
        b.addIntLit 1
    # the compiler's identity: in the key, as a package installs it with an
    # mtime maybe older than the objects
    let ccExe = findExe(ccArgs[0])
    let ccKey = ccArgs.join("\x1f") & "\x1f" & ccExe & "\x1f" & $getLastModTime(ccExe)

    # Commands for custom backends (`{.build(builder, tool[, args]).}`): each
    # module routes its Leng IR through `tool`, an external program compiled on
    # demand by the *generic* `builder` command (e.g. `"nimony c"`, `"nim c"`,
    # `"nimony c --path:…"`). Nothing about the builder or tool names is
    # hardcoded: the builder's first token is the program (resolved via
    # `findTool`, so `nimony` -> `bin/`, `nim` -> PATH), the rest is passed
    # verbatim, and the tool exe is written via `-o:` (accepted by both nim and
    # nimony). A tool already present in `bin/` (a known name) is used as-is.
    var backendToolExe = initTable[string, string]()      # toolName -> exe path
    var backendToolBuild = initTable[string, string]()    # toolName -> source (only if we build it)
    var backendToolBuilderCmd = initTable[string, string]() # toolName -> builder command string
    var builderCmdName = initTable[string, string]()      # builder string -> nifmake cmd name
    var customLinkerName = ""   # "" = no custom linker; else overrides the link step
    var customLinkerArgs = ""
    for bt in c.backendTools:
      wantTool(bt.toolName, bt.toolSrc, bt.builder, c.config.nifcachePath,
               backendToolExe, backendToolBuild, backendToolBuilderCmd, builderCmdName)
    # A `{.bundle.}` module overrides the link step; the first one wins.
    for bn in c.bundles:
      if customLinkerName.len == 0:
        customLinkerName = bn.toolName
        customLinkerArgs = bn.args
        wantTool(bn.toolName, bn.toolSrc, bn.builder, c.config.nifcachePath,
                 backendToolExe, backendToolBuild, backendToolBuilderCmd, builderCmdName)
    if c.backendTools.len > 0 or c.bundles.len > 0:
      # One build command per distinct builder string: `<prog> <rest…> -o:<exe> <src>`.
      for builder, cmdName in builderCmdName:
        let toks = builder.splitWhitespace
        b.withTree "cmd":
          b.addSymbolDef cmdName
          b.addStrLit toks[0]                 # program; expandCommand resolves via findTool
          for i in 1 ..< toks.len:            # subcommand + flags, verbatim
            b.addStrLit toks[i]
          b.withTree "output":
            b.addStrLit "-o:"
          b.addKeyw "input"
      # Routing command per distinct tool: `<toolExe> <args> <module.c.nif> <out>`.
      # The tool exe is also a `(do …)` input (so nifmake builds it first), but is
      # referenced by index `(input 0 0)` so only the Leng IR reaches the cmdline.
      for tn, exe in backendToolExe:
        b.withTree "cmd":
          b.addSymbolDef tn
          b.addStrLit exe
          b.addKeyw "args"
          b.withTree "input":
            b.addIntLit 0
            b.addIntLit 0
          b.addKeyw "output"

    # Command for linking/archiving
    if c.cmd in {DoCompile, DoRun} and nativeSysLink:
      # Two commands: nifasm emits a relocatable object (it still bundles every
      # module's `.asm.nif`, reachable from the main one via `(input 0 0)`), and
      # the system linker combines that object with the `.compile`d foreign `.o`s
      # and any `-framework`/`-l` flags (passL) into the final executable.
      b.withTree "cmd":
        b.addSymbolDef "nifasmObj"
        b.addStrLit findTool("nifasm")
        b.addStrLit "--emit-obj"
        b.withTree "output":
          b.addStrLit "-o:"
        b.withTree "input":
          b.addIntLit 0
          b.addIntLit 0  # only the main module's .asm.nif on the command line
      b.withTree "cmd":
        b.addSymbolDef "link"
        b.addStrLit sysLinker
        for flag in targetDriverFlags(c.config):
          b.addStrLit flag
        if c.config.targetOS == osLinux:
          # nifasm keeps rodata inside `.text`, so an absolute address in a rodata
          # blob is a text relocation, which a PIE cannot have.
          b.addStrLit "-no-pie"
          b.addStrLit "-pthread"
        b.addStrLit "-o"
        b.addKeyw "output"
        b.withTree "input":
          b.addIntLit 0
          b.addIntLit -1  # nifasm object + every `.compile` and `.link` object
        b.withTree "argsext":
          b.addStrLit ".linker.args"
        if passL.len > 0:
          for arg in passL.split(' '):
            if arg.len > 0:
              b.addStrLit arg
        for i in c.passL:
          b.addStrLit i
    elif c.cmd in {DoCompile, DoRun} and native:
      # nifasm is the native linker: it takes the *main* module's `.asm.nif`
      # (`(input 0 0)`) and pulls the dependent `.asm.nif` modules from disk by
      # suffix via the shared NIF module loader. `-o:` is the colon form.
      b.withTree "cmd":
        b.addSymbolDef "link"
        b.addStrLit findTool("nifasm")
        b.withTree "output":
          b.addStrLit "-o:"
        b.withTree "input":
          b.addIntLit 0
          b.addIntLit 0  # only the main module's .asm.nif on the command line
        if c.config.osModule.len > 0:
          # With a kernel of the user's own nifasm is the whole linker, and the
          # OS module's `{.passL.}` is how it says where the image goes
          # (`--image-base:`).
          if passL.len > 0:
            for arg in passL.split(' '):
              if arg.len > 0: b.addStrLit arg
          for i in c.passL: b.addStrLit i
    elif c.cmd in {DoCompile, DoRun}:
      # Plain C/LLVM backend: `niflink` is the default linker. It reads the link
      # manifest (input 0) — every object, the app-type, and the link flags — and
      # compiles/links/archives itself, so the old per-app-type `ar` / `-shared` /
      # exe branches collapse into this one node. (A `{.build(…, linker).}` module
      # overrides it with its own tool.)
      b.withTree "cmd":
        b.addSymbolDef "link"
        b.addStrLit findTool("niflink")
        b.withTree "input":
          b.addIntLit 0
          b.addIntLit 0  # only the manifest reaches niflink's command line
        b.addKeyw "output"

    # Build rules
    if c.cmd in {DoCompile, DoRun}:
      let backend = c.config.backendDirName(c.rootNode.files[0])
      let backendDir = c.config.nifcachePath / backend

      # Split DCE — phase 1: collect the `(dce …)` section every module's
      # `.x.nif` carries, compute the global live set + generic-instance
      # resolve table, write one `<M>.live.nif` per module. Single small
      # serial node — it parses one subtree per module, not a body. Per
      # module, because one shared file would re-fire every emit whenever any
      # module's live set moves.
      b.withTree "do":
        b.addIdent "dceLive"
        b.withTree "args":
          # Not hexer's default, next to each `.x.nif`: those are shared at the
          # cache root across programs, and a live set is this program's alone.
          # `moduleLiveFile` names the same directory.
          b.addStrLit "--outdir:" & backendDir
        for i, n in pairs c.nodes:
          b.withTree "input":
            b.addStrLit moduleHexedFile(c, backendDir, i, n)
        # The program's live summary first: written on every run, so the node
        # is up to date after it ran even when no module's live set changed
        # (those are interface files, see `writeLiveFile`).
        b.withTree "output":
          b.addStrLit backendDir / c.rootNode.files[0].modname & ".dce.nif"
        for n in items c.nodes:
          b.withTree "output":
            b.addStrLit moduleLiveFile(backendDir, n)

      # Split DCE — phase 2: per-module emit. Each `(do dceEmit ...)` is
      # independent (each reads its own live.nif, read-only), so nifmake
      # parallelises them across cores.
      for i, n in pairs c.nodes:
        b.withTree "do":
          b.addIdent "dceEmit"
          b.withTree "args":
            b.addStrLit "--outdir:" & backendDir
          b.withTree "input":
            b.addStrLit moduleHexedFile(c, backendDir, i, n)
          b.withTree "input":
            b.addStrLit moduleLiveFile(backendDir, n)
          b.withTree "output":
            b.addStrLit c.config.lengcFile(n.files[0], backend)
          b.withTree "output":
            b.addStrLit lengInterfaceFile(c.config.lengcFile(n.files[0], backend))

      # Custom-backend nodes: build each tool once (depth 0) — routing tools and
      # the custom linker (every entry in `backendToolBuild`) — then route every
      # `.build` module's Leng IR through its routing tool (depth 1, parallel).
      # nifmake orders the tool build before its uses via the exe output->input
      # edge.
      for toolName, src in backendToolBuild:
        b.withTree "do":
          # `getOrDefault` (non-raising): every key is guaranteed present (the
          # tool was just registered via `wantTool`), so the `.raises` `[]` —
          # which would escape this proc's `defer` and force it to be `.raises` —
          # is avoided. Same for the other tool-table lookups below.
          b.addIdent builderCmdName.getOrDefault(backendToolBuilderCmd.getOrDefault(toolName))
          b.withTree "input":
            b.addStrLit src
          b.withTree "output":
            b.addStrLit backendToolExe.getOrDefault(toolName)
      for bt in c.backendTools:
        let lengcInput = c.config.lengcFile(bt.modFile, backend)
        let artifact = lengcInput & "." & bt.toolName & ".out.nif"
        b.withTree "do":
          b.addIdent bt.toolName
          b.withTree "args":
            for flag in splitWhitespace(bt.args):
              b.addStrLit flag
          b.withTree "input":
            b.addStrLit lengcInput
          b.withTree "input":
            b.addStrLit backendToolExe.getOrDefault(bt.toolName)
          b.withTree "output":
            b.addStrLit artifact

      # Link executable
      var objFiles = initHashSet[string]()
      if wholeProgram:
        b.withTree "do":
          b.addIdent wholeProgTool
          func wholeProgInput(c: DepContext; f: FilePair; backend: string;
                              useOptimizer: bool): string =
            # under the optimizer the whole module set switches to `.oc.nif`
            # together — the generator derives sibling filenames from the main
            # input's extension, exactly like arkham's native chain.
            if useOptimizer: result = c.config.optimizedFile(f, backend)
            else: result = c.config.lengcFile(f, backend)
          let mainCNif = wholeProgInput(c, c.rootNode.files[0], backend, useOptimizer)
          b.withTree "input":
            b.addStrLit mainCNif
          objFiles.incl mainCNif
          for v in c.nodes:
            let cn = wholeProgInput(c, v.files[0], backend, useOptimizer)
            if not objFiles.containsOrIncl(cn):
              b.withTree "input":
                b.addStrLit cn
          b.withTree "output":
            if wasm:
              b.addStrLit c.config.wasmFile(c.rootNode.files[0], backend)
            else:
              b.addStrLit c.config.jsFile(c.rootNode.files[0], backend)
      elif customLinkerName.len > 0 or (not native and not nativeSysLink):
        # Manifest-based link. The plain C/LLVM backend links through the default
        # `link` command (== `niflink`); a `{.bundle.}` module overrides it with
        # its own tool. Either way the linker is handed a manifest NIF describing
        # every project artifact + the app-type, and reads only that (`(input 0
        # 0)`); the objects/artifacts are listed as inputs purely to order them
        # before the link runs.
        # Plain `var` rather than an `if`-expression `let`: the self-hosted
        # compiler's initialization analysis can't prove the temp such an
        # expression lowers to is always assigned (see the similar note above).
        var linkNode = "link"
        if customLinkerName.len > 0: linkNode = customLinkerName
        let exe = c.config.exeFile(c.rootNode.files[0], backend)
        var objs: seq[string] = @[]
        if not native:
          # Dedup by path: a `.compile` shared object (e.g. mimalloc's
          # `nimcache_static/static.o`) can be contributed by several modules'
          # `toBuild`, and linking the same `.o` twice yields duplicate-symbol
          # errors. The manifest niflink actually links is built from `objs`, so
          # the dedup must happen here (not only on the `do`-node ordering inputs).
          var seenObjs = initHashSet[string]()
          for cfile in c.toBuild:
            let o = sharedObjFile(c.config, cfile, ccKey)
            if not seenObjs.containsOrIncl(o): objs.add o
          for v in c.nodes:
            let o = c.config.objFile(v.files[0], backend)
            if not seenObjs.containsOrIncl(o): objs.add o
          # `{.link.}` files last: a static library must follow the objects
          # that reference it.
          for f in c.linkFiles:
            if not seenObjs.containsOrIncl(f): objs.add f
        var artifacts: seq[string] = @[]
        for bt in c.backendTools:
          artifacts.add c.config.lengcFile(bt.modFile, backend) & "." & bt.toolName & ".out.nif"
        # Manifest entries: each object plus, for a `.build` module, its 4th-slot
        # per-file link flags scoped to that object; routed backend outputs follow
        # as `artifact` entries (ignored by a plain C linker, embeddable by a
        # custom one).
        var mfiles: seq[ManifestFile] = @[]
        for o in objs:
          var ff: seq[string] = @[]
          for bt in c.backendTools:
            if bt.linkFlags.len > 0 and c.config.objFile(bt.modFile, backend) == o:
              for fl in splitWhitespace(bt.linkFlags): ff.add fl
          mfiles.add ManifestFile(path: o, kind: "obj", flags: ff)
        for a in artifacts:
          mfiles.add ManifestFile(path: a, kind: "artifact", flags: @[])
        var flags = targetDriverFlags(c.config)
        if passL.len > 0:
          for f in passL.split(' '):
            if f.len > 0: flags.add f
        for f in c.passL: flags.add f
        let manifest = backendDir / (c.rootNode.files[0].modname & ".linkmanifest.nif")
        discard writeLinkManifest(manifest, exe, $c.config.appType, c.config.linker, mfiles, flags)
        b.withTree "do":
          b.addIdent linkNode
          if customLinkerName.len > 0 and customLinkerArgs.len > 0:
            b.withTree "args":
              for a in splitWhitespace(customLinkerArgs):
                b.addStrLit a
          b.withTree "input":                 # input 0: the manifest the linker reads
            b.addStrLit manifest
          for o in objs:                       # ordering: objects must be built first
            if not objFiles.containsOrIncl(o):
              b.withTree "input":
                b.addStrLit o
          for a in artifacts:                  # ordering: routed backend artifacts
            b.withTree "input":
              b.addStrLit a
          if customLinkerName.len > 0:          # ordering: a custom linker is built first
            b.withTree "input":
              b.addStrLit backendToolExe.getOrDefault(customLinkerName)
          b.withTree "output":
            b.addStrLit exe
      elif nativeSysLink:
        # First nifasm bundles every module's `.asm.nif` into one relocatable
        # object (it reads only the main one's path and pulls the rest by suffix;
        # the others are listed purely to order them before nifasm runs).
        let nativeObj = c.config.objFile(c.rootNode.files[0], backend)
        b.withTree "do":
          b.addIdent "nifasmObj"
          var asmInputs = initHashSet[string]()
          let mainAsm = c.config.asmFile(c.rootNode.files[0], backend)
          b.withTree "input":
            b.addStrLit mainAsm
          asmInputs.incl mainAsm
          for v in c.nodes:
            let a = c.config.asmFile(v.files[0], backend)
            if not asmInputs.containsOrIncl(a):
              b.withTree "input":
                b.addStrLit a
          b.withTree "output":
            b.addStrLit nativeObj
        # Then the system linker combines that object with the `.compile` objects.
        b.withTree "do":
          b.addIdent "link"
          b.withTree "input":
            b.addStrLit nativeObj
          objFiles.incl nativeObj
          for cfile in c.toBuild:
            let obj = sharedObjFile(c.config, cfile, ccKey)
            if not objFiles.containsOrIncl(obj):
              b.withTree "input":
                b.addStrLit obj
          for f in c.linkFiles:
            if not objFiles.containsOrIncl(f):
              b.withTree "input":
                b.addStrLit f
          b.withTree "output":
            b.addStrLit c.config.exeFile(c.rootNode.files[0], backend)
      else:
        # Native backend (no custom linker): nifasm links from the *main*
        # module's `.asm.nif` (input[0]) and discovers the dependent modules by
        # suffix on disk. List every module's `.asm.nif` as an input (root first)
        # so they are all built before nifasm runs, even though only input[0]
        # reaches its command line (see the `link` cmd's `(input 0 0)`).
        b.withTree "do":
          b.addIdent "link"
          let mainAsm = c.config.asmFile(c.rootNode.files[0], backend)
          b.withTree "input":
            b.addStrLit mainAsm
          objFiles.incl mainAsm
          for v in c.nodes:
            let a = c.config.asmFile(v.files[0], backend)
            if not objFiles.containsOrIncl(a):
              b.withTree "input":
                b.addStrLit a
          b.withTree "output":
            b.addStrLit c.config.exeFile(c.rootNode.files[0], backend)

      objFiles = initHashSet[string]()
      # Build object files from `.compile`d source files with custom args. Outputs
      # land in `<nimony-root>/nimcache_static/` so the same .o is reused across
      # projects — these TUs (mimalloc's `static.c`, or a user's Objective-C
      # source) don't depend on the user's project. A plain native build has no
      # such TUs (arkham/nifasm go straight to machine code); only a native build
      # that uses the `.compile` pragma (`nativeSysLink`) compiles them.
      if (not native) or nativeSysLink:
        for cfile in c.toBuild:
          let obj = sharedObjFile(c.config, cfile, ccKey)
          if not objFiles.containsOrIncl(obj):
            b.withTree "do":
              b.addIdent "cc"
              b.withTree "input":
                b.addStrLit cfile.name
              b.withTree "args":
                # `customArgs` is a free-form string holding several flags
                # (e.g. `-DMI_STATS=1 -I.../mimalloc/include`). nifmake quotes
                # each StringLit as one shell argument, so emit one StringLit
                # per whitespace-separated flag — otherwise the whole string is
                # passed as a single malformed argument and the `-I` is lost.
                for flag in splitWhitespace(cfile.customArgs):
                  b.addStrLit flag
                b.addStrLit "-MD"
              b.withTree "output":
                b.addStrLit obj
              b.withTree "depfile":
                b.addStrLit obj & ".d"
              # The object is shared by every build on the machine, parallel
              # ones included; see `atomicTmpNames` in nifmake.
              b.withTree "atomic":
                discard

      for i, v in pairs c.nodes:
        if not native and not wholeProgram:
          let obj = c.config.objFile(v.files[0], backend)
          if not objFiles.containsOrIncl(obj):
            b.withTree "do":
              b.addIdent "cc"
              b.withTree "input":
                b.addStrLit c.config.genFile(v.files[0], backend)
              b.withTree "output":
                b.addStrLit obj

        # Optionally run Shoggoth on the DCE'd `.c.nif`, producing `.oc.nif`;
        # the codegen (lengc or arkham) consumes that. Skipped entirely unless
        # `useOptimizer`, in which case the plain `.c.nif` is read.
        var lengcInput: string
        if useOptimizer:
          let optimized = c.config.optimizedFile(v.files[0], backend)
          b.withTree "do":
            b.addIdent "optimize"
            b.withTree "input":
              b.addStrLit c.config.lengcFile(v.files[0], backend)
            # Shoggoth's inter-module inliner and its function summaries read
            # the other modules' pre-optimization `.c.nif` -- any proc body,
            # not just their interface -- so all of those are this node's
            # inputs: for ordering, since nifmake starts a node as soon as its
            # own inputs are done, and for FRESHNESS, since without the edge a
            # changed callee body leaves this node's output untouched and the
            # splice inside it stale (nim-lang/nimony#1897).
            b.withTree "inputsof":
              b.addIdent "dceEmit"
              b.addStrLit ".c.nif"
            b.withTree "output":
              b.addStrLit optimized
            b.withTree "output":
              b.addStrLit lengInterfaceFile(optimized)
          lengcInput = optimized
        else:
          lengcInput = c.config.lengcFile(v.files[0], backend)

        if wholeProgram:
          discard  # no per-module codegen: the single whole-program node
                   # (see "Link executable" above) consumes the .c.nif
        elif native:
          # arkham: per-module Leng -> typed asm-NIF. arkham additionally loads
          # imported modules' `.c.nif` on demand (cross-module type/sig
          # resolution), so list those as dependency inputs to order them before
          # this module's codegen. Only input[0] (this module's lengcInput)
          # reaches arkham's command line (the `arkham` cmd uses `(input)`).
          b.withTree "do":
            b.addIdent "arkham"
            b.withTree "input":
              b.addStrLit lengcInput
            addInlineSourceInputs(b, useOptimizer)
            b.withTree "output":
              b.addStrLit c.config.asmFile(v.files[0], backend)
        else:
          # Build C/LLVM IR files from .c.nif files. lengc splices the bodies
          # of imported `.inline` procs into this translation unit, reading
          # them out of the callee module's `.c.nif` under `--nimcache`, so
          # those files are inputs of this node exactly as they are of
          # `arkham`'s (nim-lang/nimony#1897). Only input[0] (this module's
          # `lengcInput`) reaches lengc's command line (the cmd uses `(input)`).
          b.withTree "do":
            b.addIdent "lengc"
            b.withTree "args":
              b.addStrLit "--nimcache:" & backendDir
            if i == 0:
              b.withTree "args":
                b.addStrLit "--isMain"
            b.withTree "input":
              b.addStrLit lengcInput
            addInlineSourceInputs(b, useOptimizer)
            b.withTree "input":
              b.addStrLit lengc
            b.withTree "output":
              b.addStrLit c.config.genFile(v.files[0], backend)

        # Build .x.nif files from .s.nif files via hexer. A stdlib module's
        # is built by the stdlib's own build file (`generateStdBackendBuildFile`).
        if i == 0 or not v.files[0].std:
          emitHexerNode(c, b, v, i == 0, backendDir)

proc generateSemInstructions(c: DepContext; v: Node; b: var Builder; isMain: bool) =
  b.withTree "do":
    b.addIdent "nimsem"
    b.withTree "args":
      if v.isSystem:
        b.addStrLit "--isSystem"
      elif isMain:
        b.addStrLit "--isMain"
      # Module files are passed as args (primary first, then cyclic members)
      b.addStrLit c.config.parsedFile(v.files[0], c.cmd == DoDoc)
      for i in 0 ..< v.cyclicFiles.len:
        let idx = v.cyclicFiles[i]
        b.addStrLit c.config.parsedFile(v.files[idx], c.cmd == DoDoc)
    # Input: parsed file
    var seenDeps = initHashSet[string]()
    for i in 0 ..< v.files.len:
      let f = v.files[i]
      let pf = c.config.parsedFile(f, c.cmd == DoDoc)
      if not seenDeps.containsOrIncl(pf):
        b.withTree "input":
          b.addStrLit pf
    # Input: the compiler: a rebuilt nimsem must redo every module's results,
    # a stdlib module's (`stdCacheDir`) and a project's alike.
    b.withTree "input":
      b.addStrLit c.nimsem
    # Input: dependencies
    for j in 0 ..< v.deps.len:
      let i = v.deps[j]
      let idxFile = c.config.indexFile(c.nodes[i].files[0], c.nodes[i].plugin, c.cmd == DoDoc)
      if not seenDeps.containsOrIncl(idxFile):
        b.withTree "input":
          b.addStrLit idxFile
    # Input: the executables of the plugins this module may run. They are
    # outputs of `pluginbuild` nodes, so nifmake builds them first and re-sems
    # the module when one of them changes.
    var plugins: seq[string] = @[]
    for p in uncheckedBorrow(v.plugins): plugins.add p
    sort plugins, cmpNames
    for p in plugins:
      b.withTree "input":
        b.addStrLit c.pluginExe(p)
    # Input: the files last build's sem read — what `plugins.dependsOn`
    # reported and what `slurp` folded. Nothing in the module's own source
    # names them, so without this a changed data file leaves the `.s.nif`
    # looking current.
    var lostFileDep = false
    for i in 0 ..< v.fileDeps.len:
      let f = v.fileDeps[i]
      if not semos.fileExists(f):
        lostFileDep = true
      elif not seenDeps.containsOrIncl(f):
        b.withTree "input":
          b.addStrLit f
    let docMode = c.cmd == DoDoc
    # A module whose sem consulted `isMainModule` and was last semchecked in
    # the other role is stale although no input changed (nim-lang/nimony#2830).
    let wrongRole = v.semmedRole == (if isMain: SemmedAsLib else: SemmedAsMain)
    # A module last semchecked with other options is stale too, whichever
    # build in this nimcache that was (doc/internals/ic.md, rule 4). A module
    # with no `.s.deps.nif` recorded nothing; it is stale because that file
    # is one of its outputs, which nifmake sees.
    let key = if v.files[0].std: c.stdOptionKey else: c.config.optionKey
    let wrongOptions = v.semmedRecorded and v.semmedKey != key
    if lostFileDep or wrongRole or wrongOptions:
      # A deleted file cannot be an input (nifmake wants a file or a rule for
      # each), and neither the role nor the options are a file at all, so the
      # re-sem is forced by an input written now, newer than the outputs. That
      # settles after one build: the re-sem no longer finds the lost file and
      # so no longer records it, and it records the role and the options it
      # ran with. The interface file stays, so if it comes out the same it
      # still spares the importers.
      let stamp = c.config.semmedFile(v.files[0], v.plugin, docMode) & ".resem"
      let tmp = atomicTempPath(stamp)
      vfsWrite(tmp, "")
      publishShared tmp, stamp
      b.withTree "input":
        b.addStrLit stamp
    # Outputs: semmed file, index file and the record for primary module.
    # The outputs are nifmake's to judge: the driver runs outside the stdlib
    # cache's lock, while other builds' nimsems write and read there, and a
    # `.s.nif` it removed there failed their importers with "cannot open"
    # (nimsem writes the `.s.nif`, then the index, then the `.s.deps.nif`; a
    # driver in between saw no record). nifmake judges under the lock, once
    # the build it waited for is done.
    b.withTree "output":
      b.addStrLit c.config.semmedFile(v.files[0], v.plugin, docMode)
    b.withTree "output":
      b.addStrLit c.config.indexFile(v.files[0], v.plugin, docMode)
    b.withTree "output":
      b.addStrLit c.config.deps2File(v.files[0])
    # Outputs for cyclic group members:
    for i in 0 ..< v.cyclicFiles.len:
      let idx = v.cyclicFiles[i]
      b.withTree "output":
        b.addStrLit c.config.semmedFile(v.files[idx], v.plugin, docMode)
      b.withTree "output":
        b.addStrLit c.config.indexFile(v.files[idx], v.plugin, docMode)
      b.withTree "output":
        b.addStrLit c.config.deps2File(v.files[idx])

proc generatePluginSemInstructions(c: DepContext; v: Node; b: var Builder) =
  #[ An import plugin fills `nimcache/<plugin>` for us. It is our job to
  generate index files for all `.nif` files in there. Both the frontend and
  the backend needs these files. But we want the index generation to happen
  in parallel. We cannot iterate over the files in the plugin directory as
  it is empty until the plugin has run. So unfortunately this logic lives in
  the v2 plugin.
  ]#
  b.withTree "do":
    b.addIdent v.plugin
    b.withTree "input":
      b.addStrLit v.files[0].nimFile
    b.withTree "output":
      b.addStrLit c.config.semmedFile(v.files[0], v.plugin)
    b.withTree "output":
      b.addStrLit c.config.indexFile(v.files[0], v.plugin)

proc generateFrontendBuildFile(c: DepContext; commandLineArgs: seq[string]; cmd: Command;
                               std: bool): string =
  ## The frontend's build file: with `std` the part of the graph that is the
  ## stdlib's, built in `stdcachePath` before this build's own part runs. In
  ## either, a node of the other part is no rule, only an input.
  var b = nifbuilder.open(8000)
  let nimcache = if std: c.config.stdcachePath else: c.config.nifcachePath

  b.addHeader()
  b.withTree "stmts":
    # Command definitions
    defineNiflerCmd(b, c.nifler, preserveDocs = c.cmd == DoDoc, shared = std)
    if not std:
      # the root of a stdlib plugin's sub-compile, in the project's part
      defineNiflerCmd(b, c.nifler, preserveDocs = c.cmd == DoDoc, shared = true,
                      name = "niflershared")

    b.withTree "cmd":
      b.addSymbolDef "nimsem"
      b.addStrLit c.nimsem
      emitFrontendArgs(b, c.config, commandLineArgs, nimcache)
      if c.config.cycles: b.addStrLit "--cycles"
      b.addStrLit "--optionkey:" & (if std: c.stdOptionKey else: c.config.optionKey)
      b.addStrLit "m"
      b.addKeyw "args"
      # Module files are passed via (args) in each (do nimsem) block

    if cmd == DoCheck and not std:
      b.withTree "cmd":
        b.addSymbolDef "idetools"
        b.addStrLit c.nimsem
        emitFrontendArgs(b, c.config, commandLineArgs, nimcache)
        if c.config.cycles: b.addStrLit "--cycles"
        b.addStrLit "idetools"
        b.addKeyw "args"
        b.withTree "input":
          b.addIntLit 0
          b.addIntLit -1 # all inputs

    var pluginNames: seq[string] = @[]
    for name in c.pluginSources.keys:
      if c.isStdPlugin(name) == std: pluginNames.add name
    sort pluginNames, cmpNames
    if pluginNames.len > 0:
      # `nimsem <frontend args> plugin <source> <exe>`: builds a `{.plugin.}`
      # executable, validator included. One node per plugin, below.
      b.withTree "cmd":
        b.addSymbolDef "pluginbuild"
        b.addStrLit c.nimsem
        emitFrontendArgs(b, c.config, commandLineArgs, nimcache)
        b.addStrLit "plugin"
        b.addKeyw "input"
        b.addKeyw "output"

    for plugin in c.foundPlugins:
      if std: break  # import plugins are a project's, never the stdlib's
      b.withTree "cmd":
        b.addSymbolDef plugin
        b.addStrLit plugin
        b.addKeyw "args"
        b.withTree "input":
          b.addIntLit 0  # main parsed file
        b.withTree "output":
          b.addIntLit 0  # semmed file output
        # index file output is not explicitly passed to the plugin!
        #b.withTree "output":
        #  b.addIntLit 1  # index file output

    # Build rules for plugin executables. Every sem node that may run one
    # lists it as an input, which is what orders the build and makes it happen
    # exactly once, however many modules share the plugin.
    for name in pluginNames:
      b.withTree "do":
        b.addIdent "pluginbuild"
        b.withTree "input":
          b.addStrLit c.pluginSources.getOrDefault(name)
        b.withTree "input":
          b.addStrLit c.nimsem
        # the modules the plugin imported last time it was built (#2785):
        let inputs = pluginDepFile(c.pluginExe(name))
        if semos.fileExists(inputs):
          var files: seq[string] = @[]
          readDependencies inputs, files
          for f in files:
            if semos.fileExists(f):
              b.withTree "input":
                b.addStrLit f
        b.withTree "output":
          b.addStrLit c.pluginExe(name)

    # Build rules for semantic checking
    var i = 0
    for v in c.nodes:
      if v.files[0].std != std:
        discard "the other part's"
      elif v.plugin.len == 0:
        generateSemInstructions c, v, b, i == 0
      else:
        generatePluginSemInstructions c, v, b
      inc i

    # Build rules for parsing
    var seenFiles = initHashSet[string]()
    for v in c.nodes:
      if v.plugin.len > 0:
        continue
      for i in 0..<v.files.len:
        if v.files[i].std != std: continue
        let f = c.config.parsedFile(v.files[i], c.cmd == DoDoc)
        if not seenFiles.containsOrIncl(f):
          let nimFile = v.files[i].nimFile
          if nimFile.endsWith(".nif"):
            continue
          b.withTree "do":
            b.addIdent(if not std and v.files[i].sharedParse: "niflershared" else: "nifler")
            b.withTree "input":
              b.addStrLit nimFile
            b.withTree "output":
              b.addStrLit f

    if cmd == DoCheck and not std and c.config.toTrack.mode != TrackNone:
      b.withTree "do":
        b.addIdent "idetools"
        for v in c.nodes:
          let s = c.config.semmedFile(v.files[0], v.plugin)
          b.withTree "input":
            b.addStrLit s

  let content = b.extract()
  if std:
    result = writeStdBuildFile(c, content)
  else:
    result = c.config.nifcachePath / c.rootNode.files[0].modname & ".build.nif"
    onRaiseQuit writeFile(result, content)

proc addFrontendKey(b: var Builder; config: NifConfig) =
  ## Every option nimsem's results depend on: what `isDefined` answers from and
  ## what reaches nimsem's command line. The root module is deliberately not
  ## part of it: `executeExpr`'s const-eval sub-compile is a second build in the
  ## same nimcache with the same options but a generated root
  ## (`nim<checksum>.p.nif`). With the root in the key the two invalidated each
  ## other on every run, so each re-semmed everything the other had just done.
  ## The options do belong here: the `.s.nif` artifacts are keyed by module
  ## name and shared between all roots. The search paths reach nimsem's
  ## command line too but are not here, because this key names the stdlib
  ## cache's directory (`stdCacheDir`); they are in the key of every module
  ## outside it (`optionKey`).
  b.withTree "frontend":
    # a later `-d:key` replaces an earlier one (`addDefine`), so the defines
    # are a set and their order is noise
    var defines = config.defines
    sort defines
    for d in defines:
      b.withTree "define":
        b.addStrLit d
    b.withTree "mm":
      b.addStrLit config.mm
    if config.cycles: b.addKeyw "cycles"
    b.withTree "bits":
      b.addIntLit config.bits
    b.withTree "cpu":
      b.addStrLit $config.targetCPU
    b.withTree "os":
      b.addStrLit $config.targetOS
      if config.osModule.len > 0: b.addStrLit config.osModule
    b.withTree "app":
      b.addStrLit $config.appType
    b.withTree "cc":
      b.addStrLit config.ccKey
    b.withTree "checks":
      b.addStrLit config.checkFlags
    if config.inlineFrames: b.addKeyw "inlineframes"

proc addBackendKey(b: var Builder; c: DepContext; passC, passL: string) =
  ## The options only the backend phase reads. Which backend it is needs no
  ## entry: every backend has a directory of its own.
  b.withTree "backend":
    b.withTree "opt":
      b.addStrLit $c.config.optLevel
    b.withTree "cpuextensions":
      for kind in succ(low(CpuExtension))..high(CpuExtension):
        if kind in c.config.cpuExtensions:
          b.addStrLit $kind
    b.withTree "cpupresets":
      for kind in succ(low(CpuPreset))..high(CpuPreset):
        if kind in c.config.cpuPresets:
          b.addStrLit $kind
    b.withTree "cc":
      b.addStrLit c.config.cc
    b.withTree "linker":
      b.addStrLit c.config.linker
    b.withTree "passc":
      b.addStrLit passC
      for x in c.passC: b.addStrLit x
    b.withTree "passl":
      b.addStrLit passL
    if c.config.layoutFile.len > 0:
      b.withTree "layout":
        b.addStrLit c.config.layoutFile
    if c.config.jsBrowser: b.addKeyw "browser"
    if c.config.hostImports: b.addKeyw "hostImports"
    if c.config.exportAll: b.addKeyw "exportAll"

func backendMemoFile(c: DepContext): string =
  c.config.nifcachePath / c.config.backendDirName(c.rootNode.files[0]) / "config.nif"

proc optionKey(config: NifConfig; stdcache: bool): string =
  ## The digest of the frontend key, which nimsem records in every
  ## `.s.deps.nif` it writes (`(optionkey …)`). The options are kept per
  ## module, not per nimcache: a build reruns only its own modules, so a
  ## nimcache-wide record of the last build's options says nothing about the
  ## modules other builds made and this one did not import.
  ##
  ## Without `stdcache`, the key of a module outside the stdlib cache: also
  ## the current directory and the search paths, which name such a module and
  ## the modules it refers to (`modnames.moduleSuffix`). A `.s.nif` refers to
  ## other modules by name, so one made where they had other names is stale:
  ## reused, a type declared in a module named two ways met itself as another
  ## type. The key is conservative: a module whose own and imported names did
  ## not change is semchecked again too, as a `.s.nif` can refer to a renamed
  ## module it does not import (through an importer's interface). A stdlib
  ## module is named the same in every build, and the stdlib cache's
  ## directory is named by the frontend key alone (`stdCacheDir`).
  var b = nifbuilder.open(200)
  b.addHeader()
  b.withTree "config":
    addFrontendKey b, config
    if not stdcache:
      b.withTree "cwd":
        b.addStrLit onRaiseQuit(os.getCurrentDir())
      for p in config.paths:
        # as `moduleSuffix` reads it: `lib`, `lib/` and `./lib` name one directory
        b.withTree "path":
          b.addStrLit normalizedPath(onRaiseQuit(absolutePath(p)))
  result = computeChecksum(b.extract())

proc backendMemo(c: DepContext; passC, passL: string): string =
  ## The frontend key is part of it: the sem results this main's backend
  ## artifacts were made from may come from a build that ran under another
  ## configuration, and no file's mtime records that.
  var b = nifbuilder.open(400)
  b.addHeader()
  b.withTree "config":
    addFrontendKey b, c.config
    addBackendKey b, c, passC, passL
  result = b.extract()

proc memoDiffers(c: DepContext; path, memo: string): bool =
  ## True when `path` does not record `memo`, i.e. when the artifacts of the
  ## stage it describes were made under another configuration and have to be
  ## produced again.
  ##
  ## A memo is something nimony keeps for itself, not an `(input)` of any
  ## node. It used to be one, and that was the wrong model twice over: no tool
  ## reads it, and an mtime cannot express "already built against this". Once
  ## the file was newer than outputs that a re-run had legitimately left
  ## untouched (interface files that come out the same keep their old mtime),
  ## every node stayed stale against it on every later build — for good. "The options changed" means re-run the stage, which is what the
  ## caller says to nifmake outright.
  result = c.forceRebuild or not semos.fileExists(path) or
           onRaiseQuit(readFile(path)) != memo

proc execBackend(cmd, memoPath, memo: string; changed: bool) =
  ## Runs the backend stage. Nothing else builds into this main's directory,
  ## so its memo is recorded only once the stage has gone through.
  exec cmd
  if changed: onRaiseQuit writeFile(memoPath, memo)

proc stdCacheDir*(config: NifConfig; moduleFlags: set[ModuleFlag]): string =
  ## The stdlib's cache for builds with `config`'s frontend key:
  ## `<cache>/stdlib/<toolchain root>/<bin dir>/<key>`, `<cache>/stdlib` being
  ## `--stdcache`'s root when one is given. One per toolchain
  ## root and bin dir, because the tools are what made the artifacts: the boot
  ## stages build with compilers of their own, side by side. Within one, a
  ## rebuilt tool makes the nodes stale (`toolInputs`).
  ##
  ## `cycles` is no part of the key: the runtime the `mm` names decides it,
  ## and the driver learns it only by reading that runtime, in this cache.
  ## `--compat`, `--noSystem` and `--keepsemtree` are, although the per-build
  ## memo does without them: they change what the stdlib's sem produces, and
  ## a stdlib cache outlives any one project's choice of them.
  var c = config
  c.cycles = false
  var b = nifbuilder.open(200)
  b.withTree "config":
    addFrontendKey b, c
    if config.compat: b.addKeyw "compat"
    if SkipSystem in moduleFlags: b.addKeyw "nosystem"
    if config.keepSemTree: b.addKeyw "keepsemtree"
  let (root, bin) = splitPath(normalizedPath(getAppDir()))
  let base = if config.stdcacheRoot.len > 0: config.stdcacheRoot
             else: getCacheDir("nimony") / "stdlib"
  result = base / uhashBase36(root) / bin / uhashBase36(b.extract())

proc checkStdImports(c: DepContext) =
  ## A stdlib module importing one that is not: its `.s.nif`, shared by every
  ## build with this key, would depend on this build's sources.
  for v in c.nodes:
    if v.files[0].std:
      for i in 0 ..< v.deps.len:
        let w = c.nodes[v.deps[i]]
        if not w.files[0].std:
          quit "stdlib module " & v.files[0].nimFile & " imports " &
               w.files[0].nimFile & ", which is not part of the toolchain"

proc initDepContext(config: sink NifConfig; project: string; isFinal, forceRebuild: bool; moduleFlags: set[ModuleFlag]; cmd: Command): DepContext =
  # `--docs` is nifler's alone: it attaches `##` comments the way Nim's parser
  # does, and nifler2 has no such mode
  let nifler = if cmd == DoDoc: findTool("nifler") else: parserTool()
  result = DepContext(nifler: nifler, config: config, rootNode: nil,
    forceRebuild: forceRebuild, moduleFlags: moduleFlags, nimsem: findTool("nimsem"),
    cmd: cmd, isGeneratingFinal: isFinal)
  var p = result.modulePair(project)
  # The root is compiled as the main module, which a stdlib module never is
  # in the cache all builds share. Its parse is still shared when it is a
  # toolchain file (`FilePair.sharedParse`).
  p.std = false
  let root = Node(files: @[p], id: 0, parent: -1, active: 0, isSystem: IsSystem in moduleFlags)
  result.rootNode = root
  result.nodes.add root
  result.processedModules[p.modname] = 0
  if not isFinal and cmd != DoDoc and not forceRebuild:
    preparse result.config, nifler, project, {SkipSystem, IsSystem} * moduleFlags == {}
  traverseDeps result, p, root
  checkStdImports result
  if not isFinal:
    propagatePlugins result

func jobsArg(config: NifConfig): string =
  if config.parallelBuild > 0: " -j:" & $config.parallelBuild
  else: " -j"

proc buildGraphForEval*(config: NifConfig; mainNifFile: string; dependencyNifFiles: seq[string];
    flags: set[BuildFlag]; moduleFlags: set[ModuleFlag]) =
  ## Build graph starting from already-processed .nif files instead of .nim files
  const requiredStdlibModules = [
    "std/writenif.nim", "std/syncio.nim", "std/math.nim", "std/formatfloat.nim"
  ]
  const requiredObjFiles = ["static.o"]

  # Generate a simplified build file that works with .nif files
  let buildFile = config.nifcachePath / splitModulePath(mainNifFile).name & ".exec.build.nif"
  var b = nifbuilder.open(buildFile)

  b.addHeader()
  b.withTree "stmts":
    # Command definitions (reuse existing logic)
    defineNiflerCmd(b, parserTool())

    b.withTree "cmd":
      b.addSymbolDef "nimsem"
      b.addStrLit findTool("nimsem")
      if config.baseDir.len > 0:
        b.addStrLit "--base:" & config.baseDir
      # Match the outer frontend build file's `--cc:VAL` so nifmake's
      # per-cmd staleness check sees the same argv on both sides — without
      # this the static-eval helper's nifmake decides the existing
      # sysvq0asl.s.nif is stale and tries to rewrite it, and on Windows
      # the open fails because the outer (paused) nimsem still has the
      # file mmap'd via nifreader.
      if config.ccKey.len > 0:
        b.addStrLit "--cc:" & config.cc
      if config.cycles: b.addStrLit "--cycles"
      b.addStrLit "m"
      b.addKeyw "args"
      b.withTree "input":
        b.addIntLit 0  # main parsed file

    b.withTree "cmd":
      b.addSymbolDef "lengc"
      b.addStrLit findTool("lengc")
      b.addStrLit "c"
      b.addStrLit "--compileOnly"
      for fact in platformFacts(config):
        b.addStrLit "--plat:" & fact
      b.addKeyw "args"
      b.addKeyw "input"

    defineHexerCmds(b, findTool("shoggoth"), config.bits, platform.CpuInfos[config.targetCPU].endian == bigEndian,
                    config.targetOS, config.checkFlags, config.backend == backendNative,
                    config.cycles)

    b.withTree "cmd":
      b.addSymbolDef "cc"
      b.addStrLit config.cc
      for flag in targetDriverFlags(config):
        b.addStrLit flag
      b.addStrLit "-c"
      b.addStrLit "-Wno-attributes"
      b.addStrLit "-fwrapv"
      # See the sibling cc cmd above: real-GCC-only workaround for the gcc-14
      # arm64 stringop-overflow false positive. macOS and Android commonly
      # spell clang as `gcc`.
      if extractCCKey(config.cc) != "clang" and
          config.targetOS notin {osMacosx, osIos, osAndroid}:
        b.addStrLit "-Wno-stringop-overflow"
      b.addKeyw "args"
      b.addKeyw "input"
      b.addStrLit "-o"
      b.addKeyw "output"

    b.withTree "cmd":
      b.addSymbolDef "link"
      b.addStrLit config.linker
      for flag in targetDriverFlags(config):
        b.addStrLit flag
      b.addStrLit "-o"
      b.addKeyw "output"
      b.withTree "input":
        b.addIntLit 0
        b.addIntLit -1  # all inputs
      b.withTree "argsext":
        b.addStrLit ".linker.args"
      # Clang on MinGW: native PE TLS code-gen + LLD lays out `.tls$` so the
      # loader sees it correctly; ld.bfd does not, leading to startup segfaults.
      if extractCCKey(config.linker) == "clang" and config.targetOS == osWindows:
        b.addStrLit "-fuse-ld=lld"

    # Collect all .nif files for DCE analysis
    var allNifFiles: seq[string] = @[]

    for module in requiredStdlibModules:
      let writenifNimFile = stdlibFile(module)
      let writenifSuffix = moduleSuffix(writenifNimFile, config)
      allNifFiles.add(writenifSuffix)
      let writenifNifFile = config.nifcachePath / writenifSuffix & ".p.nif"
      let writenifSemmedFile = config.nifcachePath / writenifSuffix & ".s.nif"
      let writenifHexedFile = config.nifcachePath / writenifSuffix & ".x.nif"

      # Process writenif.nim with nifler to generate .nif file
      b.withTree "do":
        b.addIdent "nifler"
        b.withTree "input":
          b.addStrLit writenifNimFile
        b.withTree "output":
          b.addStrLit writenifNifFile

      # Process writenif .nif file with nimsem for semantic analysis
      b.withTree "do":
        b.addIdent "nimsem"
        b.withTree "input":
          b.addStrLit writenifNifFile
        b.withTree "output":
          b.addStrLit writenifSemmedFile

      b.withTree "do":
        b.addIdent "hexer"
        b.withTree "input":
          b.addStrLit writenifSemmedFile
        b.withTree "output":
          b.addStrLit writenifHexedFile


    var allRequiredStdlibModules = initHashSet[string]()
    for f in allNifFiles:
      allRequiredStdlibModules.incl f

    for depNifFile in dependencyNifFiles:
      let depName = depNifFile.splitModulePath.name
      if depName in allRequiredStdlibModules:
        continue
      allNifFiles.add(depName)
      let depHexedFile = config.nifcachePath / depName & ".s.nif"

      # Process dependency .nif file with hexer first
      b.withTree "do":
        b.addIdent "hexer"
        b.withTree "input":
          b.addStrLit depNifFile
        b.withTree "output":
          b.addStrLit depHexedFile

    # Build rules for main file
    let mainName = mainNifFile.splitModulePath.name
    allNifFiles.add(mainName)
    let mainHexedFile = config.nifcachePath / mainName & ".x.nif"

    # Process main .nif file with hexer first
    b.withTree "do":
      b.addIdent "hexer"
      b.withTree "args":
        b.addStrLit "--isMain"
      b.withTree "args":
        b.addStrLit "--app:" & $config.appType
      b.withTree "input":
        b.addStrLit mainNifFile
      b.withTree "output":
        b.addStrLit mainHexedFile

    b.withTree "do":
      b.addIdent "dce"
      for nifFile in allNifFiles:
        b.withTree "input":
          b.addStrLit config.nifcachePath / nifFile & ".x.nif"
        b.withTree "output":
          b.addStrLit config.nifcachePath / nifFile & ".c.nif"

    var objFiles: seq[string] = @[]
    for objFile in requiredObjFiles: objFiles.add(config.nifcachePath / objFile)
    for i, nifFile in pairs allNifFiles:
      b.withTree "do":
        b.addIdent "lengc"
        if i == 0:
          b.withTree "args":
            b.addStrLit "--isMain"
        b.withTree "input":
          b.addStrLit config.nifcachePath / nifFile & ".c.nif"
        b.withTree "output":
          b.addStrLit config.nifcachePath / nifFile & ".c"

      let objFile = config.nifcachePath / nifFile & ".o"
      b.withTree "do":
        b.addIdent "cc"
        b.withTree "input":
          b.addStrLit config.nifcachePath / nifFile & ".c"
        b.withTree "output":
          b.addStrLit objFile
      objFiles.add(objFile)

    # Link all object files to create executable
    let exeFile = config.nifcachePath / "main" & (when defined(windows): ".exe" else: "")
    b.withTree "do":
      b.addIdent "link"
      for objFile in objFiles:
        b.withTree "input":
          b.addStrLit objFile
      b.withTree "output":
        b.addStrLit exeFile
  b.close()

  # Execute the build using nifmake
  let nifmakeCmd = quoteShell(findTool("nifmake")) &
    (if ForceRebuild in flags: " --force" else: "") &
    (if config.baseDir.len > 0: " --base:" & quoteShell(config.baseDir) else: "") &
    jobsArg(config) & " run " & quoteShell(buildFile)
  exec(nifmakeCmd)
  exec(exeFile)

func progArg(flags: set[BuildFlag]; lo, hi: int; closes = true): string =
  # nifmake itself routes the bar (terminal-only); we only suppress it where
  # nimony asked for silence or machine-readable output. `closes` picks
  # `--done`, the project's own run that ends the line with `[100%] done`;
  # the stdlib's runs only draw into the same range.
  if SilentMake in flags or Report in flags: ""
  elif closes: "--done:" & $lo & "," & $hi & " "
  else: "--progress:" & $lo & ":" & $hi & " "

proc buildGraph*(config: sink NifConfig; project: string;
    flags: set[BuildFlag];
    commandLineArgs, commandLineArgsLengc: seq[string]; moduleFlags: set[ModuleFlag]; cmd: Command;
    passC, passL: string, executableArgs: string) =
  let nifmake = findTool("nifmake")
  let forceRebuild = ForceRebuild in flags

  if config.compat:
    # importing Nim's configuration is nifler's `config` command: it runs Nim's
    # own config and NimScript evaluation, which nifler2 does not link
    let nifler = findTool("nifler")
    let cfgNif = config.nifcachePath / moduleSuffix(project, []) & ".cfg.nif"
    exec quoteShell(nifler) & " config " & quoteShell(project) & " " &
      quoteShell(cfgNif)
    parseNifConfig cfgNif, config

  if config.stdcachePath.len == 0 and (cmd != DoDoc or config.stdcacheRoot.len > 0):
    # Without `--stdcache`, `nimony doc` keeps everything in its own nimcache:
    # its `.pc.nif`/`.sc.nif` carry the comments, which no other build wants.
    config.stdcachePath = stdCacheDir(config, moduleFlags)
  if config.stdcachePath.len > 0:
    onRaiseQuit createDir(path(config.stdcachePath))
  var c = initDepContext(config, project, false, forceRebuild, moduleFlags, cmd)
  if c.config.depFile.len > 0:
    writeDepFile c, c.config.depFile
  # found in the runtime's nifler deps, which the later phases do not read
  config.cycles = c.config.cycles
  # Before the build file: `generateSemInstructions` compares it with each
  # module's, and the `nimsem` command passes it on.
  config.optionKey = optionKey(c.config, stdcache = false)
  c.config.optionKey = config.optionKey
  c.stdOptionKey = optionKey(c.config, stdcache = true)
  let buildFilename = generateFrontendBuildFile(c, commandLineArgs, cmd, std = false)
  #echo "run with: nifmake run ", buildFilename
  when defined(windows) and not defined(nimony):
    putEnv("CC", "gcc")
    putEnv("CXX", "g++")
  let nifmakeBase = quoteShell(nifmake) &
    (if forceRebuild: " --force" else: "") &  # Use generic force flag
    (if Profile in flags: " --profile" else: "") &
    (if Report in flags: " --report" else: "") &
    (if config.baseDir.len > 0: " --base:" & quoteShell(config.baseDir) else: "")
  let nifmakeCommand = nifmakeBase & jobsArg(config) & " run "
  # The stdlib's part of a stage runs first, in the cache that every build
  # with this key shares. nifmake takes the lock only when something is
  # stale, so concurrent builds wait for one another only when there is work.
  #
  # No `--report`: what the stdlib's part has to do depends on what other
  # builds left in the cache, and a report counts this build's own work.
  let stdCommand = quoteShell(nifmake) &
    (if forceRebuild: " --force" else: "") &
    (if Profile in flags: " --profile" else: "") &
    (if config.baseDir.len > 0: " --base:" & quoteShell(config.baseDir) else: "") &
    " --lock:" & quoteShell(config.stdcachePath / "lock") & jobsArg(config) & " run "

  # `nimony c` drives nifmake for the frontend (0..50%) and the backend or
  # docs (51..100%); `DoCheck` stops after the frontend (0..100%), or with
  # `--fullCheck` runs hexer over the project's modules in the second half. Within a
  # phase the stdlib's run and the project's run share the range, and only
  # the project's run (`--done`) closes the line.
  let fullCheck = cmd == DoCheck and FullCheck in flags
  let frontHi = if cmd != DoCheck or fullCheck: 50 else: 100

  if c.hasStdNodes:
    exec stdCommand & progArg(flags, 0, frontHi, closes = false) &
      quoteShell(generateFrontendBuildFile(c, commandLineArgs, cmd, std = true))
  exec nifmakeCommand & progArg(flags, 0, frontHi) & quoteShell(buildFilename)
  reportWarnings c

  if cmd == DoDoc:
    c = initDepContext(config, project, true, forceRebuild, moduleFlags, cmd)
    let docCacheDir = c.config.nifcachePath / "docs"
    let docOut = docOutDir(c.config)
    let projectRoot = toUnixPath(absoluteParentDir(c.rootNode.files[0].nimFile))
    let stdlibRoot = toUnixPath(stdlibDir())
    onRaiseQuit createDir(path(docCacheDir))
    onRaiseQuit createDir(path(docOut))
    # Pre-create the per-module subdirectories under outdir. dagon writes to
    # `<outdir>/<relpath>` and won't auto-mkdir intermediate components.
    for v in c.nodes:
      if v.plugin.len > 0: continue
      let relp = deriveRelpath(v.files[0].nimFile, projectRoot, stdlibRoot)
      let parent = docOut / parentDir(relp)
      if parent.len > 0 and parent != docOut:
        onRaiseQuit createDir(path(parent))
    let buildDocFilename = generateDocBuildFile(c)
    exec nifmakeCommand & progArg(flags, 51, 100) & quoteShell(buildDocFilename)
    return

  if cmd != DoCheck:
    # Parse `.s.deps.nif`.
    # It is generated by nimsem and doesn't contains modules imported under `when false:`.
    # https://github.com/nim-lang/nimony/issues/985
    c = initDepContext(config, project, true, forceRebuild, moduleFlags, cmd)
    let backend = c.config.nifcachePath / c.config.backendDirName(c.rootNode.files[0])
    onRaiseQuit createDir(path(backend))
    onRaiseQuit createDir(path(sharedObjDir(c.config)))
    if c.hasStdNodes:
      onRaiseQuit createDir(path(c.config.stdBackendDir))
      exec stdCommand & progArg(flags, 51, 100, closes = false) &
        quoteShell(generateStdBackendBuildFile(c))
    let buildFinalFilename = generateFinalBuildFile(c, commandLineArgsLengc, passC, passL)
    # Linkers (gcc/clang/ld/ar) don't auto-create the output directory.
    # When the user passes `--out:bin/foo` or `--outdir:bin`, materialise
    # `bin/` here. Nim does the same in `prepareToWriteOutput`.
    var exeOutPath = c.config.exeFile(c.rootNode.files[0], c.config.backendDirName(c.rootNode.files[0]))
    if c.config.backend == backendWasm:
      exeOutPath = c.config.wasmFile(c.rootNode.files[0], c.config.backendDirName(c.rootNode.files[0]))
    elif c.config.backend == backendJs:
      exeOutPath = c.config.jsFile(c.rootNode.files[0], c.config.backendDirName(c.rootNode.files[0]))
    let exeOutDir = exeOutPath.parentDir
    if exeOutDir.len > 0:
      onRaiseQuit createDir(path(exeOutDir))
    let beMemoFile = backendMemoFile(c)
    let beMemo = backendMemo(c, passC, passL)
    let backendChanged = memoDiffers(c, beMemoFile, beMemo)
    execBackend nifmakeBase & (if backendChanged: " --rerun" else: "") &
        jobsArg(config) & " run " & progArg(flags, 51, 100) & quoteShell(buildFinalFilename),
      beMemoFile, beMemo, backendChanged

  if fullCheck:
    # `check --fullCheck` reports what `c` reports before it calls a C compiler, and some
    # of that comes from hexer (e.g. a type without `=dup`/`=copy` that is
    # copied). Hexer needs only the frontend's output; lengc, the C compiler
    # and the linker are not run.
    c = initDepContext(config, project, true, forceRebuild, moduleFlags, cmd)
    onRaiseQuit createDir(path(c.config.nifcachePath / c.config.backendDirName(c.rootNode.files[0])))
    let buildCheckFilename = generateCheckBuildFile(c)
    exec nifmakeCommand & progArg(flags, 51, 100) & quoteShell(buildCheckFilename)

  if Stats in flags:
    # Walk every source module in the dep graph and sum line counts. Counting
    # `\n` bytes in each `.nim` is cheap (sub-millisecond per file at this
    # scale); no caching needed since this only fires under `--stats`.
    var totalLines = 0
    var totalBytes = 0
    var nimFiles = 0
    var seen = initHashSet[string]()
    for v in c.nodes:
      if v.plugin.len > 0: continue
      for i in 0 ..< v.files.len:
        let f = v.files[i]
        if not f.nimFile.endsWith(".nim"): continue
        if seen.containsOrIncl(f.nimFile): continue
        if not semos.fileExists(f.nimFile): continue
        try:
          let s = readFile(f.nimFile)
          inc nimFiles
          totalBytes += s.len
          # Count newlines; treat a file with no trailing newline as
          # contributing one extra line for its last content line.
          var n = 0
          for ch in s:
            if ch == '\n': inc n
          if s.len > 0 and s[^1] != '\n': inc n
          totalLines += n
        except:
          discard
    echo "[stats] ", nimFiles, " modules, ",
         totalLines, " LOC, ", totalBytes, " bytes"

  if cmd != DoCheck:
    if cmd == DoRun:
      let backend = c.config.backendDirName(c.rootNode.files[0])
      if c.config.backend == backendWasm:
        # A .wasm module needs a host; run it under node with the standard
        # shim (tests/ithaqua/run_wasm.js provides env.nim_write/nim_exit).
        # The `j` renderer needs none: its preamble is the host face.
        let shim = compilerDir() / "tests" / "ithaqua" / "run_wasm.js"
        exec "node " & quoteShell(shim) & " " &
             quoteShell(c.config.wasmFile(c.rootNode.files[0], backend)) & executableArgs
      elif c.config.backend == backendJs:
        # The .js program is host-native: the preamble defines its own
        # `nim_write`/`nim_exit`/memory face, so unlike wasm it needs no shim
        # around it — node runs the file as it stands.
        exec "node " &
             quoteShell(c.config.jsFile(c.rootNode.files[0], backend)) & executableArgs
      else:
        # absolute: a bare `--out:name` is no path to the shell
        exec quoteShell(onRaiseQuit(absolutePath(c.config.exeFile(c.rootNode.files[0], backend)))) & executableArgs
