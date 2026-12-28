#       Nifmake tool
# (c) Copyright 2025 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

## Nifmake is a make-like tool that is used by Nimony to implement parallel
## and incremental compilation. Nifmake can run a dependency graph as specified
## by a .nif file or it can translate this file to a Makefile.

import std/[assertions, os, strutils, sequtils, tables, hashes, times, monotimes, sets, parseopt, syncio, osproc, algorithm, terminal]
import ".." / lib / [bitabs, lineinfos, nifreader, tooldirs, argsfinder, vfs, nifpools, nimversion]
when defined(windows):
  import std/[winlean, widestrs]
else:
  import std/posix

when defined(haiku):
  # On Haiku wait4 lives in libbsd
  {.passl: "-lbsd".}

# Inspired by https://gittup.org/tup/build_system_rules_and_algorithms.pdf
#[
build_partial_DAG(DAG, change_list)
   foreach file_changed in change_list {
     add_node(DAG, file_changed)
   }

add_node(DAG, node)
  add node to DAG
  dependency_list = get_dependencies(node)
  foreach dependency d in dependency_list {
    if d is not in DAG { add_node(DAG, d) }
    add link (node -> d) to DAG
  }

update(DAG)
  file_list = topological_sort(DAG)
  foreach file in file_list {
    perform command to update file
  }

Example for a .nif file:

```nif
(stmts
  (cmd :nifler "nifler" (input) (output))
  (do nifler
    (input "a.nim")
    (output "a.p.nif")
  )
)
```

]#

type
  NodeState = enum
    nsUnvisited
    nsInStack
    nsVisited

  Command* = object
    name*: string
    tokens*: TokenBuf
    ext*: string

  InputsOf* = object
    cmd*: string      ## the command whose nodes' outputs are meant
    suffix*: string   ## only the outputs ending in this; "" = all of them

  Phase* = object
    ## One distinct `(inputsof <cmd> "suffix")`: the outputs it stands for,
    ## kept as one input of its consumers rather than expanded into theirs.
    ## Expanded, N consumers of an N-module phase were N*N input edges to
    ## set up and N*N mtimes to compare on every build (nim-lang/nimony#3430).
    files*: seq[string]
    barrier*: int     ## the node that depends on every producer of `files`

  Node* = object
    cmdIdx*: int      # index into Dag.commands
    inputs*: seq[string]
    outputs*: seq[string]
    args*: seq[string]
    deps*: seq[int]   # node IDs this depends on
    inputsOf*: seq[InputsOf]
      ## commands whose outputs are inputs of this node; resolved into
      ## `phases` once the whole file is parsed (see `resolveInputsOf`)
    phases*: seq[int]
      ## `Dag.phases` whose files are inputs of this node, next to `inputs`
    feeds*: seq[int]
      ## `Dag.phases` this node's outputs belong to
    barrier*: bool
      ## stands for a phase in the DAG: depends on all its producers, is
      ## depended on by all its consumers, runs nothing
    state*: NodeState
    depth*: int       # depth in the DAG for parallel execution
    atomic*: bool
      ## `(atomic)`: the command writes to temporary files that replace the
      ## outputs only once it succeeded, see `runDag`
    depfile*: string
      ## `(depfile "x.d")`: an output listing (make syntax) what the command
      ## read; inputs too, so `--rerun` spares the node

  Dag* = object
    nodes*: seq[Node]
    nameToId*: Table[string, int]
    maxDepth*: int    # maximum depth in the DAG
    commands*: seq[Command]  # bidirectional mapping of commands
    phases*: seq[Phase]
    baseDir*: string

  CliCommand = enum
    cmdRun, cmdMakefile, cmdHelp, cmdVersion

  CliOption = enum
    Parallel, Force, Rerun, Verbose, Profile, Report, Progress, Done, KeepGoing

  CmdStats = object
    sec: float
    count: int
    peakKiB, sumKiB: int  ## peak RSS of the hungriest invocation / all summed
    peakLabel: string     ## the node that hit `peakKiB`

  ProfileData* = object
    parseTime: float
    dagSetupTime: float
    cmdStats: Table[string, CmdStats]
    heaviest: seq[tuple[kib: int, cmdName, label: string]]
      ## the `HeaviestShown` hungriest nodes, descending
    spans: seq[tuple[start, finish: int64, kib: int]]
      ## lifetime (monotonic nanoseconds) and peak RSS of every executed node;
      ## `concurrentPeak` sweeps these for the build's memory high-water mark
    execWallTime: float

proc addSpace(result: var string) {.inline.} =
  if result.len > 0 and result[^1] != ' ': result.add ' '

proc addFilename(result: var string; filename, prefix, suffix: string) =
  if filename.len > 0:
    result.addSpace()
    if prefix.len > 0: result.add prefix
    # This is not a bug, a suffix is always assumed to be part of the filename
    # and so also subject to quoting:
    result.add (suffix & filename).quoteShell

proc expandCommand(cmd: Command; inputs, outputs, args: seq[string]; baseDir: string): string =
  result = ""
  if cmd.tokens.len == 0:
    quit "undeclared command: " & cmd.name

  var n = readonlyCursorAt(cmd.tokens, 0)
  var toolArgs: seq[string] = @[]
  if n.kind == StrLit:
    let tool = findTool(n.strVal)
    result.add quoteShell(tool)
    inc n
    if baseDir.len > 0 and cmd.ext.len > 0:
      let argsFile = findArgs(baseDir, extractArgsKey(tool) & cmd.ext)
      processArgsFile argsFile, toolArgs, ToolArgs

  while n.hasMore:
    if n.kind == StrLit:
      addSpace(result)
      # each StrLit is one argument; without quoting an argument
      # containing a space (e.g. a forwarded `--define:key=a b` or a path)
      # splits into several (tool names and filenames are quoted already)
      result.add quoteShell(n.strVal)
      inc n
    elif n.isTagLit:
      let tag = globalTags.tags[n.cursorTagId]
      if tag == "args":
        # Add explicit arguments from the .nif file
        for i in 0..<args.len:
          addSpace(result)
          result.add quoteShell(args[i])
        # Add tool-specific arguments (from .args files). `processArgsFile`
        # already split them into argv entries, so each one is quoted like
        # any other argument: an `.args` file found in some ancestor
        # directory must not be able to inject shell syntax.
        for arg in toolArgs:
          addSpace(result)
          result.add quoteShell(arg)
        skip n  # advance past the (args …) subtree
      else:
        let L = if tag == "output": outputs.len else: inputs.len
        var a = 0
        var b = 0
        var prefix = ""
        var suffix = ""
        n.into:
          if n.hasMore and n.kind == StrLit:
            prefix = n.strVal
            inc n
          if n.hasMore and n.kind == IntLit:
            a = int n.intVal
            if a < 0: a = L + a
            b = a
            inc n
          if n.hasMore and n.kind == IntLit:
            b = int n.intVal
            if b < 0: b = L + b
            inc n
          if n.hasMore and n.kind == StrLit:
            suffix = n.strVal
            inc n
          while n.hasMore: skip n
        case tag
        of "input":
          for i in a..b:
            if i >= 0 and i < inputs.len:
              addFilename(result, inputs[i], prefix, suffix)
        of "output":
          for i in a..b:
            if i >= 0 and i < outputs.len:
              addFilename(result, outputs[i], prefix, suffix)
        else:
          raiseAssert "unsupported tag in `cmd` definition: " & tag
    else:
      raiseAssert "unsupported token in `cmd` definition: " & $n.kind

proc registerCommand(dag: var Dag; cmdName: string; ext: string): int =
  for i in 0..<dag.commands.len:
    if dag.commands[i].name == cmdName:
      return i
  result = dag.commands.len
  dag.commands.add Command(name: cmdName, ext: ext)

proc addNode(dag: var Dag; cmdName: string;
             inputs, outputs, args: sink seq[string]; ext: string;
             inputsOf: sink seq[InputsOf] = @[]; atomic = false;
             depfile = ""): int =
  ## Add a build node to the DAG and return its ID
  result = dag.nodes.len
  let cmdIdx = registerCommand(dag, cmdName, ext)
  let node = Node(
    cmdIdx: cmdIdx,
    inputs: inputs,
    outputs: outputs,
    args: args,
    deps: @[],
    inputsOf: inputsOf,
    state: nsUnvisited,
    depth: 0,
    atomic: atomic,
    depfile: depfile
  )
  dag.nodes.add(node)

  # Map outputs to this node
  for output in outputs:
    dag.nameToId[output] = result

proc resolveInputsOf(dag: var Dag) =
  ## Turn each node's `(inputsof <cmd> ["suffix"])` entries into phases: every
  ## output of every node that runs `<cmd>`, or those of them that end in
  ## `suffix`. One phase per distinct entry, shared by all nodes that name it,
  ## with a barrier node so that a consumer has one edge to the phase instead
  ## of one per producer. Done as a post-pass because a `do` rule may name a
  ## command whose nodes appear later in the file.
  var byCommand = initTable[string, seq[int]]()
  for nodeId in 0 ..< dag.nodes.len:
    byCommand.mgetOrPut(dag.commands[dag.nodes[nodeId].cmdIdx].name, @[]).add nodeId
  var byKey = initTable[(string, string), int]()
  for nodeId in 0 ..< dag.nodes.len:
    for i in 0 ..< dag.nodes[nodeId].inputsOf.len:
      let x = dag.nodes[nodeId].inputsOf[i]
      var phaseId = byKey.getOrDefault((x.cmd, x.suffix), -1)
      if phaseId < 0:
        if x.cmd notin byCommand:
          quit "`inputsof` names a command with no nodes: " & x.cmd
        phaseId = dag.phases.len
        let barrierId = dag.nodes.len
        var barrier = Node(cmdIdx: -1, barrier: true, state: nsUnvisited)
        var files: seq[string] = @[]
        for producerId in byCommand[x.cmd]:
          var feeds = false
          for output in dag.nodes[producerId].outputs:
            if output.endsWith(x.suffix):
              files.add output
              feeds = true
          if feeds:
            dag.nodes[producerId].feeds.add phaseId
            barrier.deps.add producerId
        dag.nodes.add barrier
        dag.phases.add Phase(files: files, barrier: barrierId)
        byKey[(x.cmd, x.suffix)] = phaseId
      if phaseId notin dag.nodes[nodeId].phases:
        dag.nodes[nodeId].phases.add phaseId

proc findDependencies(dag: var Dag; nodeId: int) =
  ## Find dependencies for a node and link them
  var node = addr dag.nodes[nodeId]
  var seen = initHashSet[int]()
  for depId in node.deps: seen.incl depId
  for input in node.inputs:
    let depId = dag.nameToId.getOrDefault(input, -1)
    if depId >= 0 and depId != nodeId and not seen.containsOrIncl(depId):
      node.deps.add(depId)
  for phaseId in node.phases:
    let depId = dag.phases[phaseId].barrier
    if not seen.containsOrIncl(depId):
      node.deps.add(depId)

proc touchOutputs(node: Node; opt: set[CliOption]) =
  ## `--force` gives every output a fresh mtime, including those a tool left
  ## untouched via `OnlyIfChanged`. Done *after* the node ran, never by
  ## deleting the outputs first: a const-eval or plugin sub-compile shares the
  ## nimcache and may be reading them right now (writes are atomic renames,
  ## so replacing a file under a reader is fine; removing it is not).
  let now = getTime()
  for output in node.outputs:
    if vfsExists(output):
      try:
        setLastModificationTime(output, now)
      except:
        if Verbose in opt:
          stderr.writeLine "Warning: Could not touch artifact: ", output

type
  StatEntry = tuple[exists: bool, mtime: int64]
  StatCache = object
    ## Memoizes one `stat` per path for the length of a build. A node names
    ## every module's Leng file (see `addInlineSourceInputs` in Nimony's
    ## `deps.nim`), so the same path is asked about once per node: on a no-op
    ## `nimsem` rebuild that was 88k `newfstatat` calls for ~1.3k distinct
    ## files. Only a node writing its outputs can change what a `stat` says,
    ## and `invalidate` is called exactly there.
    entries: Table[string, StatEntry]
    bumped: Bumped
      ## the outputs this run left untouched and re-stamped, see `Bumped`
    phases: seq[PhaseStamp]
      ## per `Dag.phases`: the newest mtimes among its files, computed once
      ## and recomputed only after one of its producers wrote or bumped them

  Bump = object
    ## A file whose mtime still is `stamp` has the content it had at `before`:
    ## a consumer whose outputs are older than that never read it (its last run
    ## failed, say).
    stamp: int64           ## the mtime this nifmake run gave the file
    before: int64          ## the mtime it had

  Bumped = Table[string, Bump]
    ## The outputs this nifmake run left untouched and re-stamped.

  PhaseStamp = object
    known: bool
    newest: int64          ## newest mtime among the phase's files
    newestContent: int64   ## newest `contentMtime` among them

proc initStatCache(dag: Dag): StatCache =
  StatCache(entries: initTable[string, StatEntry](), bumped: default(Bumped),
            phases: newSeq[PhaseStamp](dag.phases.len))

proc stat(sc: var StatCache; path: string): StatEntry =
  sc.entries.withValue(path, e):
    return e[]
  let exists = vfsExists(path)
  result = (exists, if exists: vfsMtime(path) else: low(int64))
  sc.entries[path] = result

proc invalidate(sc: var StatCache; node: Node) =
  for output in node.outputs:
    sc.entries.del output
  for phaseId in node.feeds:
    sc.phases[phaseId].known = false

proc contentMtime(sc: StatCache; path: string; mtime: int64): int64 =
  ## `mtime`, or what it was before this run bumped the file.
  let b = sc.bumped.getOrDefault(path, Bump(stamp: mtime, before: mtime))
  result = if b.stamp == mtime: b.before else: mtime

proc phaseStamp(sc: var StatCache; dag: Dag; phaseId: int): PhaseStamp =
  if not sc.phases[phaseId].known:
    var r = PhaseStamp(known: true, newest: low(int64), newestContent: low(int64))
    for f in dag.phases[phaseId].files:
      let e = sc.stat(f)
      if e.exists:
        r.newest = max(r.newest, e.mtime)
        r.newestContent = max(r.newestContent, sc.contentMtime(f, e.mtime))
    sc.phases[phaseId] = r
  result = sc.phases[phaseId]

proc forget(sc: var StatCache; dag: Dag; node: Node) =
  ## What another build may have written since we looked: a node's outputs
  ## and, through the nodes producing them, its inputs.
  sc.invalidate node
  for input in node.inputs:
    sc.entries.del input
  for phaseId in node.phases:
    for f in dag.phases[phaseId].files:
      sc.entries.del f
    sc.phases[phaseId].known = false

proc depfileEntries(path: string): seq[string] =
  ## The prerequisites in a gcc/clang depfile (`-MD -MF`); `@[""]` (a
  ## missing file) if it cannot be read.
  let s = try: vfsRead(path) except IOError, OSError: return @[""]
  var i = 0
  while i < s.len and not (s[i] == ':' and (i+1 == s.len or s[i+1] in Whitespace)): inc i
  result = @[]
  var cur = ""
  inc i
  while i <= s.len:
    if i < s.len - 1 and s[i] == '\\' and s[i+1] in {' ', '#'}: inc i; cur.add s[i]
    elif i < s.len - 1 and s[i] == '$' and s[i+1] == '$': inc i; cur.add '$'
    elif i == s.len or s[i] in Whitespace or (s[i] == '\\' and i+1 < s.len and s[i+1] in Newlines):
      if cur.len > 0: result.add cur
      cur = ""
    else: cur.add s[i]
    inc i

proc absolutizeDepfile(path: string) =
  ## Relative to the compiler's cwd, which a later build need not share.
  if not vfsExists(path): return
  var s = "deps:"
  for e in depfileEntries(path):
    s.add " " & absolutePath(e).multiReplace(("$", "$$"), ("#", "\\#"), (" ", "\\ "))
  vfsWrite(path, s & "\n")

type
  Staleness = enum
    UpToDate
    OnlyBumped  ## every input newer than the outputs is a file this run
                ## bumped: bump the outputs too instead of running
    Stale

proc staleness(sc: var StatCache; dag: Dag; node: Node): Staleness =
  ## The freshest output is the staleness reference (max, not min): a run
  ## rewrites only the outputs whose content changed (`OnlyIfChanged`), and
  ## when it rewrote none, `bumpOutputs` re-stamps them all. Either way the
  ## freshest output says "the node ran since its inputs last changed".
  # A barrier only orders; it has nothing to build.
  if node.barrier:
    return UpToDate
  # Nodes with no outputs are side-effectful (e.g. idetools printing to stdout);
  # always run them.
  if node.outputs.len == 0:
    return Stale
  var freshestOutput = low(int64)
  var oldestOutput = high(int64)
  for output in node.outputs:
    let o = sc.stat(output)
    # A missing output is the one unconditional reason to run.
    if not o.exists:
      return Stale
    if o.mtime > freshestOutput:
      freshestOutput = o.mtime
    oldestOutput = min(oldestOutput, o.mtime)
  if node.depfile.len > 0:
    # against the oldest output: the rewritten depfile must not hide a header
    let deps = depfileEntries(node.depfile)
    if deps.len == 0: return Stale  # a real one lists the source at least
    for dep in deps:
      let d = sc.stat(dep)
      if not d.exists or d.mtime > oldestOutput: return Stale

  result = UpToDate
  for input in node.inputs:
    let i = sc.stat(input)
    if i.exists and i.mtime > freshestOutput:
      if sc.contentMtime(input, i.mtime) > freshestOutput:
        return Stale
      result = OnlyBumped
  for phaseId in node.phases:
    let p = sc.phaseStamp(dag, phaseId)
    if p.newestContent > freshestOutput:
      return Stale
    if p.newest > freshestOutput:
      result = OnlyBumped

proc needsRebuild(sc: var StatCache; dag: Dag; node: Node): bool =
  ## Called before this run bumped anything: a node that is only `OnlyBumped`
  ## counts as stale, which is what an estimate or a fresh nifmake has to
  ## assume.
  staleness(sc, dag, node) != UpToDate

proc inputStamp(sc: var StatCache; dag: Dag; node: Node): int64 =
  ## The newest mtime among the node's inputs, read before it runs: what
  ## its outputs are stamped with when the run leaves them as they were. An
  ## input saved while the tool runs is newer than this, so the node runs
  ## again next time.
  result = low(int64)
  for input in node.inputs:
    let i = sc.stat(input)
    if i.exists and i.mtime > result:
      result = i.mtime
  for phaseId in node.phases:
    result = max(result, sc.phaseStamp(dag, phaseId).newest)

proc outputMtimes(sc: var StatCache; node: Node): seq[int64] =
  result = newSeq[int64](node.outputs.len)
  for i, output in node.outputs:
    let o = sc.stat(output)
    result[i] = if o.exists: o.mtime else: low(int64)

when defined(windows):
  proc setMtimeNs(path: string; ns: int64): bool =
    const FileWriteAttributes = 0x100'i32
    let h = createFileW(newWideCString(path), FileWriteAttributes,
                        FILE_SHARE_READ or FILE_SHARE_WRITE or FILE_SHARE_DELETE,
                        nil, OPEN_EXISTING, FILE_FLAG_BACKUP_SEMANTICS, 0)
    if h == INVALID_HANDLE_VALUE: return false
    # 100ns intervals since 1601; the mtimes nifmake reads have that grain.
    let v = ns div 100 + 116444736000000000'i64
    # DWORD is `int32`: a plain conversion of the low half raises for half of
    # all timestamps.
    var ft = FILETIME(dwLowDateTime: cast[DWORD](uint32(v and 0xFFFF_FFFF'i64)),
                      dwHighDateTime: cast[DWORD](uint32(v shr 32)))
    result = setFileTime(h, nil, nil, addr ft) != 0
    discard closeHandle(h)
else:
  var AtFdCwd {.importc: "AT_FDCWD", header: "<fcntl.h>".}: cint
  var UtimeOmit {.importc: "UTIME_OMIT", header: "<sys/stat.h>".}: clong
  proc utimensat(dirfd: cint; path: cstring; times: ptr array[2, Timespec];
                 flags: cint): cint {.importc, header: "<sys/stat.h>".}

  proc setMtimeNs(path: string; ns: int64): bool =
    ## Nanoseconds, the grain nifmake compares with. `os.setLastModificationTime`
    ## goes through `utimes` and drops the last three digits, which would put
    ## a bumped output below its stamp and re-fire its node forever.
    var ts = default(array[2, Timespec])
    ts[0].tv_nsec = UtimeOmit   # leave the access time alone
    ts[1].tv_sec = posix.Time(ns div 1_000_000_000'i64)
    ts[1].tv_nsec = clong(ns mod 1_000_000_000'i64)
    result = utimensat(AtFdCwd, cstring(path), addr ts, 0) == 0

proc bumpOutputs(sc: var StatCache; node: Node; stamp: int64) =
  ## The node's outputs keep their content but must say "up to date with
  ## inputs as of `stamp`": re-stamp them, and remember it so that their
  ## consumers in this run bump instead of running. An output that cannot be
  ## re-stamped is not remembered: its node then runs again next time. Nor is
  ## one already at or past the stamp (only `--rerun` runs a node whose
  ## outputs are not older than its inputs): nothing says what its
  ## consumers last read.
  for output in node.outputs:
    let o = sc.stat(output)
    if o.exists and o.mtime < stamp and setMtimeNs(output, stamp):
      sc.bumped[output] = Bump(stamp: stamp, before: o.mtime)
      sc.entries[output] = (true, stamp)
      for phaseId in node.feeds:
        sc.phases[phaseId].known = false

proc visit(nodes: var seq[Node]; nodeId: int; sortedNodes: var seq[int]; maxDepth: var int): bool =
  case nodes[nodeId].state
  of nsInStack:
    # Cycle detected
    result = false
  of nsVisited:
    result = true
  of nsUnvisited:
    nodes[nodeId].state = nsInStack
    var nodeDepth = 0
    for depId in nodes[nodeId].deps:
      if not visit(nodes, depId, sortedNodes, maxDepth):
        result = false
        return
      nodeDepth = max(nodeDepth, nodes[depId].depth)
    nodes[nodeId].depth = nodeDepth + 1
    maxDepth = max(maxDepth, nodes[nodeId].depth)
    nodes[nodeId].state = nsVisited
    sortedNodes.add(nodeId)
    result = true

proc topologicalSort(dag: var Dag): seq[int] =
  ## Perform topological sort on the DAG, then re-order by depth. The DFS
  ## post-order is already a valid topological order; sorting by depth on top
  ## of it is what makes the order a useful dispatch priority for `runDag` —
  ## among the nodes that are ready at the same moment, the one whose
  ## dependency chain is shortest starts first, which keeps a parallel run
  ## deterministic and puts the widest fan-out in front.
  result = @[]
  dag.maxDepth = 0

  for i in 0..<dag.nodes.len:
    if dag.nodes[i].state == nsUnvisited:
      if not visit(dag.nodes, i, result, dag.maxDepth):
        quit "Circular dependency detected in build graph"

  let nodes = addr dag.nodes
  result.sort proc(a, b: int): int = cmp(nodes[a].depth, nodes[b].depth)

proc failed(command: string; exitCode = 0) =
  ## Name the command that failed. A build that fans out over many processes is
  ## only debuggable if the output that a child left behind can be tied back to
  ## the command that produced it -- a bare "SIGSEGV" in a CI log names neither
  ## the tool nor the module it was working on.
  stdout.write "nifmake: command failed"
  if exitCode != 0:
    stdout.write " (exit code "
    stdout.write $exitCode
    stdout.write ")"
  stdout.write ": "
  stdout.writeLine command
  stdout.flushFile()

proc toSeconds(d: Duration): float =
  float(d.inNanoseconds) / 1e9

const HeaviestShown = 10

proc recordCmd(profile: var ProfileData; cmdName, label: string;
               start, finish: MonoTime; peakKiB: int) =
  let e = addr profile.cmdStats.mgetOrPut(cmdName, CmdStats())
  e.sec += toSeconds(finish - start)
  inc e.count
  e.sumKiB += peakKiB
  if peakKiB > e.peakKiB:
    e.peakKiB = peakKiB
    e.peakLabel = label
  if peakKiB > 0:
    profile.spans.add (start.ticks, finish.ticks, peakKiB)
    var i = profile.heaviest.len
    while i > 0 and profile.heaviest[i-1].kib < peakKiB: dec i
    if i < HeaviestShown:
      profile.heaviest.insert((peakKiB, cmdName, label), i)
      if profile.heaviest.len > HeaviestShown: profile.heaviest.setLen HeaviestShown

type
  CmdStatus = enum
    Enqueued, Running, Finished, Failed

  Progressor = object
    ## Live percentage indicator. `total` is the number of nodes we expect to
    ## (re)build this run; `done` counts the ones that actually ran. The shown
    ## percentage is remapped into `[lo, hi]` so a caller that runs nifmake in
    ## several phases (Nimony's frontend/backend split) can hand each phase a
    ## sub-range and present one continuous 0..100% bar across processes.
    ## `closes` (`--done`) marks the run that owns the line: only it prints
    ## `done` and the newline when its range ends at 100.
    active, closes: bool
    done, total, lo, hi: int

proc nodeLabel(dag: Dag; node: Node): string =
  ## Short human-facing label for the artifact a node produces.
  if node.barrier: "<phase>"
  elif node.outputs.len > 0: extractFilename(node.outputs[0])
  else: dag.commands[node.cmdIdx].name

proc countToBuild(dag: var Dag; sortedNodes: seq[int]; opt: set[CliOption];
                  sc: var StatCache): int =
  ## Estimate how many nodes will run, propagating staleness along the DAG:
  ## a node rebuilds if it is stale itself or any dependency will rebuild.
  ## `sortedNodes` is depth-ordered (deps first), so a single forward pass
  ## suffices. This is an upper bound — an unchanged interface file does not
  ## re-trigger its dependents — so the bar can finish a hair early; the
  ## caller forces the final reading to `hi`.
  result = 0
  var willBuild = newSeq[bool](dag.nodes.len)
  for nodeId in sortedNodes:
    let node = addr dag.nodes[nodeId]
    var w = not node.barrier and
            (Force in opt or (Rerun in opt and node.depfile.len == 0) or
             needsRebuild(sc, dag, node[]))
    if not w:
      for depId in node.deps:
        if willBuild[depId]: w = true; break
    willBuild[nodeId] = w
    if w and not node.barrier: inc result

proc draw(p: Progressor; label: string) =
  if not p.active: return
  let frac = if p.total <= 0: 100 else: clamp(p.done * 100 div p.total, 0, 100)
  let pct = p.lo + frac * (p.hi - p.lo) div 100
  # `\r` rewinds to column 0, `\e[K` clears any leftover from a longer label.
  # The trailing `\r` parks the cursor back at column 0 so a child process that
  # streams its own output (a compile error, a warning) overwrites the bar in
  # place instead of getting glued onto the end of the parked bar line.
  stdout.write "\r[" & align($pct, 3) & "%] " & label & "\e[K\r"
  stdout.flushFile()

proc finish(p: Progressor) =
  if not p.active: return
  let last = p.closes and p.hi >= 100
  p.draw(if last: "done" else: "")
  # Only the `--done` run whose range ends at 100 closes the line; every other
  # run leaves the cursor parked so the next nifmake process overwrites the
  # same line via `\r`.
  if last:
    stdout.write "\n"
    stdout.flushFile()

type
  Scheduler = object
    ## Ready-queue state for `runDag`'s parallel path. `pending[n]` counts the
    ## dependencies of `n` that have not completed yet; `successors[n]` is the
    ## reverse edge that decrements them. `rank` is a node's position in the
    ## topological order and is the dispatch priority, so a run stays
    ## deterministic and deps-first.
    pending: seq[int]
    successors: seq[seq[int]]
    rank: seq[int]
    ready: seq[int]
    done: int

  RunningJob = object
    process: Process
    nodeId: int
    command: string   # kept for the failure message
    cmdName: string
    label: string
    start: MonoTime
    tmpOutputs: seq[string]  # an `atomic` node's outputs, as written
    lockOffs: seq[int64]     # the `NodeLocks` bytes it holds
    stamp: int64             # `inputStamp` before the run
    before: seq[int64]       # the outputs' mtimes before the run

proc atomicTmpNames(node: Node; nodeId: int): seq[string] =
  ## Where an `atomic` node's command writes its outputs instead. The names are
  ## unique per nifmake process, so concurrent builds that share an output --
  ## the objects of `.compile`d files in Nimony's cross-project
  ## `nimcache_static/`, which every parallel test of a directory builds --
  ## never write into the same file, and no reader ever sees a half-written
  ## one: the output appears only by a rename, once complete.
  result = @[]
  let suffix = ".tmp" & $getCurrentProcessId() & "_" & $nodeId
  for output in node.outputs:
    result.add output & suffix

proc commitAtomic(node: Node; tmpOutputs: seq[string]; success: bool) =
  for i in 0 ..< tmpOutputs.len:
    let tmp = tmpOutputs[i]
    if success and fileExists(tmp):
      # Another build's identical output in place is as good as ours; no
      # output in place at all is a real failure.
      if not vfsMoveInto(tmp, node.outputs[i]) and
          not fileExists(node.outputs[i]):
        quit "nifmake: cannot move " & tmp & " to " & node.outputs[i]
    if fileExists(tmp):
      try: removeFile(tmp)
      except OSError: discard

proc initScheduler(dag: Dag; sortedNodes: seq[int]): Scheduler =
  result = Scheduler(
    pending: newSeq[int](dag.nodes.len),
    successors: newSeq[seq[int]](dag.nodes.len),
    rank: newSeq[int](dag.nodes.len),
    ready: @[],
    done: 0)
  for r, nodeId in sortedNodes:
    result.rank[nodeId] = r
  for nodeId in sortedNodes:
    # `deps` is already deduplicated by `findDependencies`, so one edge per
    # producer and the count matches the number of releases.
    for depId in dag.nodes[nodeId].deps:
      result.successors[depId].add nodeId
      inc result.pending[nodeId]
  for nodeId in sortedNodes:
    if result.pending[nodeId] == 0: result.ready.add nodeId

proc takeReady(s: var Scheduler): int =
  ## Remove and return the ready node that comes first in topological order.
  var best = 0
  for k in 1 ..< s.ready.len:
    if s.rank[s.ready[k]] < s.rank[s.ready[best]]: best = k
  result = s.ready[best]
  s.ready.del best  # order within `ready` does not matter, `rank` decides

proc complete(s: var Scheduler; nodeId: int) =
  inc s.done
  for succId in s.successors[nodeId]:
    dec s.pending[succId]
    if s.pending[succId] == 0:
      s.ready.add succId

when defined(windows):
  type
    ProcessMemoryCounters = object
      cb, pageFaultCount: DWORD
      peakWorkingSetSize, workingSetSize: uint
      quotaPeakPagedPoolUsage, quotaPagedPoolUsage: uint
      quotaPeakNonPagedPoolUsage, quotaNonPagedPoolUsage: uint
      pagefileUsage, peakPagefileUsage: uint

  proc getProcessMemoryInfo(process: Handle; counters: ptr ProcessMemoryCounters;
                            cb: DWORD): WINBOOL {.
    stdcall, dynlib: "kernel32", importc: "K32GetProcessMemoryInfo".}

  proc peakKiBOf(p: Process): int =
    ## Peak working set of a child that has just exited, 0 if Windows won't
    ## say. The pid still resolves at this point only because osproc's process
    ## handle is still open: it is the last handle to the kernel object, and
    ## `peekExitCode` (not just `close`) drops it. Call this before either of
    ## them -- see `waitForAnyJob`. Wine (10.0) answers this only for the
    ## calling process and denies it for any other, so under Wine the memory
    ## column stays empty.
    result = 0
    let h = openProcess(PROCESS_QUERY_LIMITED_INFORMATION or PROCESS_VM_READ,
                        0, DWORD(p.processID))
    if h != 0:
      var c = ProcessMemoryCounters(cb: DWORD(sizeof(ProcessMemoryCounters)))
      if getProcessMemoryInfo(h, addr c, c.cb) != 0:
        result = int(c.peakWorkingSetSize div 1024)
      discard closeHandle(h)

proc waitForAnyJob(pool: seq[RunningJob]; exitCode, peakKiB: var int;
                   blocking = true): int =
  ## Index of the first job in `pool` that has exited, with its exit code and
  ## peak memory use (resident set, KiB). Not `blocking`: -1 when none has.
  result = -1
  when defined(windows):
    # A 1ms tick is far below the cheapest node in a real build (a `nifler`
    # parse is ~2.5ms).
    while true:
      for idx in 0 ..< pool.len:
        if not osproc.running(pool[idx].process):
          # Order matters: `peekExitCode` closes the process handle (it calls
          # osproc's `closeThreadAndProcessHandle`), that handle is the last
          # one alive, and once the kernel object goes so does the pid --
          # `openProcess` then fails with ERROR_INVALID_PARAMETER and the
          # memory column reads 0. Sample the memory first.
          peakKiB = peakKiBOf(pool[idx].process)
          exitCode = try: peekExitCode(pool[idx].process) except CatchableError: -1
          return idx
      if not blocking: return -1
      sleep 1
  else:
    # Reaps with `wait4` rather than through osproc because only `wait4` hands
    # back the child's `ru_maxrss`, which covers the `sh -c` wrapper's own
    # children too. Waiting on any child is fine: `pool` holds all of them.
    # osproc never learns of the exit, so the caller must not ask it
    # (`running`, `peekExitCode`); `close` does not wait and stays safe.
    while true:
      var status: cint = 0
      var ru = default(Rusage)
      # Unlike waitpid, illumos/Solaris wait4 uses 0 for any child;
      # -1 selects process group 1 there and normally fails with ECHILD.
      const anyChild = when defined(sunos): Pid(0)
                       else: Pid(-1)
      let pid = wait4(anyChild, addr status,
                      (if blocking: cint(0) else: WNOHANG), addr ru)
      if pid == 0: return -1  # `WNOHANG` and no child has exited
      if pid < 0:
        if errno == EINTR: continue
        raiseOSError(osLastError())
      for idx in 0 ..< pool.len:
        if pool[idx].process.processID == int(pid):
          exitCode = exitStatusLikeShell(status)
          # macOS reports bytes, other supported implementations KiB.
          # illumos leaves ru_maxrss unimplemented (0): no memory column.
          peakKiB = when defined(macosx): int(ru.ru_maxrss) div 1024
                    else: int(ru.ru_maxrss)
          return idx

type
  NodeLocks = object
    ## `--lock`: the outputs that concurrent builds share are guarded node by
    ## node, not by one lock for the whole build. Two builds that need the
    ## same stale node wait for each other only on that node — the one that
    ## gets it builds it, the other finds it current — and go on in parallel
    ## everywhere else. A boot's five tools share most of their modules; a
    ## single lock ran their stdlib parts one build at a time.
    ##
    ## A node locks one byte of `file` per output, at an offset hashed from
    ## it. A collision only makes two nodes wait for each other.
    ## The OS drops a process's locks when it ends, however it ends.
    file: File          ## nil: no `--lock`, nothing is guarded
    held: Table[int64, int]
      ## offsets this process holds, with the number of running jobs on
      ## each: POSIX locks belong to the process, so two colliding jobs of
      ## ours share one, and only the last of them may release it
    key: string
      ## names `file` in `HeldEnv`: the hash of its absolute path
    ancestors: HashSet[int64]
      ## offsets of `file` that the builds this one runs inside hold for
      ## the job that (indirectly) started us: they come free only once we
      ## are done, so needing one is a cycle, not a wait (#3321)
    inherited: string   ## `HeldEnv` as we got it, extended for our jobs

const
  LockSlots = 1'i64 shl 30
  HeldEnv = "NIFMAKE_HELD"
    ## The lock bytes a job's ancestors hold, as `<key>.<offset>` entries
    ## separated by `,`. A job inherits its nifmake's own and adds the bytes
    ## of its node: a nested build that a job starts (a plugin compiled on
    ## demand, compile-time evaluation) finds there what it must not wait for.

when defined(windows):
  proc lockFileEx(hFile: Handle; flags, reserved, bytesLow, bytesHigh: DWORD;
                  overlapped: ptr OVERLAPPED): WINBOOL {.
    stdcall, dynlib: "kernel32", importc: "LockFileEx".}
  proc unlockFileEx(hFile: Handle; reserved, bytesLow, bytesHigh: DWORD;
                    overlapped: ptr OVERLAPPED): WINBOOL {.
    stdcall, dynlib: "kernel32", importc: "UnlockFileEx".}

proc openNodeLocks(path: string): NodeLocks =
  result = NodeLocks(file: nil, held: initTable[int64, int](),
                     key: $cast[uint](hash(absolutePath(path))),
                     ancestors: initHashSet[int64](),
                     inherited: getEnv(HeldEnv))
  if not open(result.file, path, fmAppend):
    quit "nifmake: cannot open the lock file " & path
  for entry in result.inherited.split(','):
    let dot = entry.find('.')
    if dot > 0 and entry.substr(0, dot-1) == result.key:
      try:
        result.ancestors.incl parseBiggestInt(entry.substr(dot+1))
      except ValueError:
        discard "not ours to judge: leave it to the build that wrote it"

proc heldByAncestor(l: NodeLocks; offs: openArray[int64]): bool =
  result = false
  for off in offs:
    if off in l.ancestors: return true

proc jobHeldEnv(l: NodeLocks; offs: openArray[int64]): string =
  ## `HeldEnv` for a job that holds `offs`.
  result = l.inherited
  for off in offs:
    if result.len > 0: result.add ','
    result.add l.key
    result.add '.'
    result.add $off

proc lockOffsets(node: Node): seq[int64] =
  ## Every build names the same output by the same absolute path. Two nodes
  ## that write a file in common wait for each other although they list other
  ## outputs first: a `{.cyclic.}` group's node lists first the member its
  ## build reached first. Sorted, so builds take shared bytes in one order.
  result = @[]
  for output in node.outputs:
    result.add int64(hash(absolutePath(output)) and Hash(LockSlots - 1))
  sort result

proc osLock(f: File; off: int64; lock: bool): bool =
  ## Takes (`lock`) or releases one byte without waiting; false when another
  ## process holds it.
  when defined(windows):
    const LockfileFailImmediately = 1'i32
    const LockfileExclusiveLock = 2'i32
    var ov = default(OVERLAPPED)
    ov.offset = DWORD(off and 0xFFFF_FFFF'i64)
    ov.offsetHigh = DWORD(off shr 32)
    let h = Handle(getOsFileHandle(f))
    result = if lock: lockFileEx(h, LockfileExclusiveLock or LockfileFailImmediately,
                                 0, 1, 0, addr ov) != 0
             else: unlockFileEx(h, 0, 1, 0, addr ov) != 0
  else:
    result = false
    let fd = getFileHandle(f)
    while true:
      if lseek(fd, Off(off), SEEK_SET) < 0:
        quit "nifmake: cannot seek in the lock file"
      if lockf(fd, (if lock: F_TLOCK else: F_ULOCK), 1) == 0: return true
      if errno != EINTR: return false

proc tryAcquire(l: var NodeLocks; off: int64): bool =
  if l.held.hasKey(off):
    inc l.held[off]
    result = true
  elif osLock(l.file, off, true):
    l.held[off] = 1
    result = true
  else:
    result = false

proc release(l: var NodeLocks; off: int64) =
  dec l.held[off]
  if l.held[off] == 0:
    l.held.del off
    discard osLock(l.file, off, false)

proc releaseAll(l: var NodeLocks; offs: openArray[int64]) =
  for off in offs: l.release off

proc tryAcquireAll(l: var NodeLocks; offs: openArray[int64]): bool =
  ## All of `offs` or none.
  result = true
  for i in 0 ..< offs.len:
    if not l.tryAcquire(offs[i]):
      for j in 0 ..< i: l.release offs[j]
      return false

var gMaxJobs = 0
  ## Concurrency cap for `--parallel:N` / `-j:N` (0 = use all cores). Set
  ## during option parsing, read in `runDag`.

proc runDag(dag: var Dag; opt: set[CliOption]; locks: var NodeLocks;
            profile: ptr ProfileData = nil;
            progressLo = 0; progressHi = 100): bool =
  ## Execute the DAG in topological order
  result = true
  let sortStart = if profile != nil: getMonoTime() else: MonoTime()
  let sortedNodes = topologicalSort(dag)
  if profile != nil:
    profile[].dagSetupTime = toSeconds(getMonoTime() - sortStart)

  var sc = initStatCache(dag)

  # The live bar is routed only where it makes sense: it needs an interactive
  # terminal, and it must not corrupt `--verbose`'s line output or `--report`'s
  # machine-readable stdout.
  var prog = Progressor(
    active: Progress in opt and Verbose notin opt and Report notin opt and isatty(stdout),
    closes: Done in opt,
    done: 0, total: 0, lo: progressLo, hi: progressHi)
  if prog.active:
    prog.total = countToBuild(dag, sortedNodes, opt, sc)
    prog.draw("")  # paint the starting reading (lo%) right away

  # Dataflow scheduling: a node starts as soon as *its own* dependencies are
  # done, not when every node of its DAG depth is. The depth-barrier version
  # this replaces made one slow node block every unrelated node one level
  # below it — measured on a cold `nimsem` build, ~40 stdlib modules each
  # waited 0.96s behind a single `nimversion` const-eval sub-compile they do
  # not import. Staleness is still evaluated at dispatch time, after the
  # dependencies have actually been written, so unchanged interface files keep
  # pruning their dependents exactly as before. A sequential run is this with
  # a single slot: `rank` dispatches in topological order.
  let jobs = if Parallel notin opt: 1
             elif gMaxJobs > 0: gMaxJobs
             else: countProcessors()
  var sched = initScheduler(dag, sortedNodes)
  var pool: seq[RunningJob] = @[]
  var aborted = false
  let execStart = if profile != nil: getMonoTime() else: MonoTime()

  var busy: seq[int] = @[]  # stale nodes another build holds the lock of
  template judge(node: Node): Staleness =
    if node.barrier: UpToDate
    elif Force in opt or (Rerun in opt and node.depfile.len == 0): Stale
    else: staleness(sc, dag, node)
  while sched.done < sortedNodes.len:
    # Dispatch everything that fits.
    while (not aborted or KeepGoing in opt) and pool.len < jobs and sched.ready.len > 0:
      let nodeId = sched.takeReady()
      let node = addr dag.nodes[nodeId]
      var verdict = judge(node[])
      var lockOffs: seq[int64] = @[]
      if verdict != UpToDate and locks.file != nil and node.outputs.len > 0:
        # Bumping writes the outputs' mtimes: it needs the lock as much as a run.
        lockOffs = lockOffsets(node[])
        if not locks.tryAcquireAll(lockOffs):
          if locks.heldByAncestor(lockOffs):
            # Waiting would never end: the holder waits for us. A nested
            # build that needs what the job that started it is building is
            # a cycle, typically a plugin whose own build runs the plugin.
            if prog.active:
              stdout.write "\n"
              stdout.flushFile()
            stderr.writeLine "nifmake: cannot build " & node.outputs.join(", ") &
              ": a build this one runs inside is building it, and waits for" &
              " this one to finish. A plugin that is needed to build itself?"
            aborted = true
            inc sched.done
            continue
          busy.add nodeId
          continue
        # The build that held it may have just built it.
        sc.forget dag, node[]
        verdict = judge(node[])
        if verdict == UpToDate: locks.releaseAll lockOffs
      if verdict == OnlyBumped:
        if Verbose in opt:
          echo "Unchanged inputs: ", node.outputs.join(", ")
        bumpOutputs(sc, node[], inputStamp(sc, dag, node[]))
        locks.releaseAll lockOffs
        sched.complete nodeId
      elif verdict == Stale:
        if Verbose in opt:
          echo "Building: ", node.outputs.join(", ")
        let tmpOutputs = if node.atomic: atomicTmpNames(node[], nodeId)
                         else: @[]
        let expandedCmd = expandCommand(dag.commands[node.cmdIdx], node.inputs,
                                        (if node.atomic: tmpOutputs else: node.outputs),
                                        node.args, dag.baseDir)
        if Verbose in opt:
          echo "Command: ", expandedCmd
        # Read before the tool starts: an input saved while it runs must come
        # out newer than the stamp.
        let stamp = inputStamp(sc, dag, node[])
        let before = outputMtimes(sc, node[])
        if lockOffs.len > 0:
          # The child inherits our environment: what it must not wait for.
          putEnv(HeldEnv, locks.jobHeldEnv(lockOffs))
        let process = startProcess(expandedCmd,
                                   options = {poStdErrToStdOut, poParentStreams, poEvalCommand})
        if lockOffs.len > 0:
          if locks.inherited.len > 0: putEnv(HeldEnv, locks.inherited)
          else: delEnv(HeldEnv)
        pool.add RunningJob(
          process: process,
          nodeId: nodeId,
          command: expandedCmd,
          cmdName: dag.commands[node.cmdIdx].name,
          label: nodeLabel(dag, node[]),
          start: (if profile != nil: getMonoTime() else: MonoTime()),
          tmpOutputs: tmpOutputs,
          lockOffs: lockOffs,
          stamp: stamp,
          before: before)
      else:
        if Verbose in opt and not node.barrier:
          echo "Up to date: ", node.outputs.join(", ")
        sched.complete nodeId

    let waiting = busy.len > 0
    if waiting:
      # Ask again once a lock may have come free, or one of ours finished.
      sched.ready.add busy
      busy.setLen 0
    if pool.len == 0:
      # Nothing running and nothing ready: either the DAG is finished, or a
      # failure left the rest unreachable.
      if not waiting or (aborted and KeepGoing notin opt): break
      sleep 2
      continue

    var exitCode = 0
    var peakKiB = 0
    let k = waitForAnyJob(pool, exitCode, peakKiB, blocking = not waiting)
    if k < 0:
      sleep 2
      continue
    let job = pool[k]
    pool.del k
    close job.process
    if profile != nil:
      profile[].recordCmd(job.cmdName, job.label, job.start, getMonoTime(),
                          peakKiB)
    inc prog.done
    prog.draw job.label
    let node = addr dag.nodes[job.nodeId]
    if exitCode == 0 and node.depfile.len > 0:
      absolutizeDepfile(if job.tmpOutputs.len > 0: job.tmpOutputs[node.outputs.find(node.depfile)]
                        else: node.depfile)
    if job.tmpOutputs.len > 0:
      commitAtomic(dag.nodes[job.nodeId], job.tmpOutputs, exitCode == 0)
    if exitCode == 0:
      sc.invalidate node[]
      if Force in opt: touchOutputs(node[], opt)
      elif node.outputs.len > 0 and outputMtimes(sc, node[]) == job.before:
        # The tool rewrote none of its outputs (`OnlyIfChanged`): they are
        # what it would have written, as of the inputs it read.
        bumpOutputs(sc, node[], job.stamp)
      locks.releaseAll job.lockOffs
      sched.complete job.nodeId
    else:
      locks.releaseAll job.lockOffs
      if prog.active:
        stdout.write "\n"
        stdout.flushFile()
      failed job.command, exitCode
      aborted = true
      inc sched.done

  if profile != nil:
    profile[].execWallTime += toSeconds(getMonoTime() - execStart)
  if aborted:
    return false

  prog.finish()

proc anyStale(dag: Dag): bool =
  ## Whether some node needs to run. Staleness spreads only from a node that
  ## is stale itself, so when none is, none runs.
  var sc = initStatCache(dag)
  result = false
  for node in dag.nodes:
    if needsRebuild(sc, dag, node): return true

proc mescape(p: string): string =
  when defined(windows):
    result = p.replace("\\", "/")
  else:
    result = p.replace(":", "\\:") # Rule separators
  result = result.multiReplace({
    " ": "\\ ",   # Spaces
    "#": "\\#",   # Comments
    "$": "$$",    # Variables
    "(": "\\(",   # Function calls
    ")": "\\)",
    "*": "\\*",   # Wildcards
    "[": "\\[",   # Pattern matching
    "]": "\\]"
  })

proc generateMakefile(dag: Dag; filename: string) =
  ## Generate a Makefile from the DAG
  var content = "# Generated by nifmake\n\n"
  content.add ".PHONY: all clean\n\n"

  # Add all target
  content.add "all:"
  for node in dag.nodes:
    for output in node.outputs:
      content.add " " & mescape(output)
  content.add "\n\n"

  # Add rules for each node
  for node in dag.nodes:
    if node.barrier: continue
    # Target line
    content.add node.outputs.map(mescape).join(" ")
    content.add ":"
    for input in node.inputs:
      content.add " " & mescape(input)
    for phaseId in node.phases:
      for input in dag.phases[phaseId].files:
        content.add " " & mescape(input)
    content.add "\n"

    # Command line
    let expandedCmd = expandCommand(dag.commands[node.cmdIdx], node.inputs, node.outputs, node.args, dag.baseDir)
    content.add "\t" & mescape(expandedCmd) & "\n\n"

  # Add clean target
  content.add "clean:\n"
  content.add "\trm -f"
  for node in dag.nodes:
    for output in node.outputs:
      content.add " " & mescape(output)
  content.add "\n"

  writeFile(filename, content)

proc parseCommandDefinition(n: var Cursor; dag: var Dag) =
  if n.kind == SymbolDef:
    let cmdName = pool.symString(n.symId)
    inc n

    var tokens = createTokenBuf(4)
    var argsext = ".args"
    while n.hasMore:
      if n.kind == StrLit:
        tokens.addStrLit n.strVal
        inc n
      elif n.isTagLit:
        let tag = globalTags.tags[n.cursorTagId]
        if tag == "argsext":
          n.into:
            if n.hasMore and n.kind == StrLit:
              argsext = n.strVal
              inc n
        elif tag in ["input", "output", "args"]:
          # Bulk-copy the (input/output/args …) subtree into `tokens`. The
          # source's sealed jumps are preserved; `tokens.openTags` is left
          # alone because the subtree is internally balanced.
          tokens.addSubtree n
          skip n
        else:
          quit "unsupported tag in `cmd` definition: " & tag
      else:
        quit "unsupported token in `cmd` definition: " & $n.kind
    # No terminator token needed: `expandCommand`'s cursor is bounded by
    # the buffer, so `hasMore` ends the loop.
    let cmdIdx = registerCommand(dag, cmdName, argsext)
    dag.commands[cmdIdx].tokens = tokens
  else:
    quit "expected symbol definition in `cmd` definition"

proc parseDoRule(n: var Cursor; dag: var Dag) =
  var cmdName: string
  if n.kind == Symbol:
    cmdName = pool.symString(n.symId)
    inc n
  elif n.kind == Ident:
    cmdName = n.strVal
    inc n
  else:
    quit "expected symbol or identifier in `do` rule"

  var inputs: seq[string] = @[]
  var outputs: seq[string] = @[]
  var args: seq[string] = @[]
  var inputsOf: seq[InputsOf] = @[]
  var atomic = false
  var depfile = ""

  # Parse imports and results
  while n.hasMore:
    if n.isTagLit:
      let tag = globalTags.tags[n.cursorTagId]
      n.into:
        if tag == "input":
          if n.hasMore and n.kind == StrLit:
            inputs.add(n.strVal)
            inc n
        elif tag == "output":
          if n.hasMore and n.kind == StrLit:
            outputs.add(n.strVal)
            inc n
        elif tag == "args":
          while n.hasMore:
            if n.kind == StrLit:
              args.add(n.strVal)
            inc n
        elif tag == "atomic":
          atomic = true
        elif tag == "depfile":
          if n.hasMore and n.kind == StrLit:
            depfile = n.strVal
            outputs.add depfile
            inc n
        elif tag == "inputsof":
          # "every output of every node running <cmd>" — the whole-program
          # dependency a codegen node has on a phase that precedes it, written
          # once instead of naming N files per node (which is N*N strings for
          # N modules and dominated the .build.nif). A string after the
          # command keeps only the outputs with that suffix.
          var x = InputsOf(cmd: "", suffix: "")
          while n.hasMore:
            if n.kind == Ident:
              x.cmd = n.strVal
            elif n.kind == Symbol:
              x.cmd = pool.symString(n.symId)
            elif n.kind == StrLit:
              x.suffix = n.strVal
            inc n
          if x.cmd.len == 0:
            quit "`inputsof` without a command"
          inputsOf.add x
        else:
          quit "unsupported tag in `do` definition: " & tag
        # Body must consume all children — mop up anything we didn't recognise.
        while n.hasMore: skip n
    else:
      quit "expected `input` or `output` in `do` definition, but found: " & $n.kind

  discard addNode(dag, cmdName, inputs, outputs, args, ".args", inputsOf, atomic, depfile)

proc parseNifFile(filename: string; baseDir: sink string): Dag =
  ## Parse a .nif file and build the DAG
  result = Dag(baseDir: baseDir)

  if not vfsExists(filename):
    quit "File not found: " & filename

  var buf = parseFromFile(filename)
  var n = beginRead(buf)

  # Parse (.nif27)(stmts ...)
  if n.isTagLit:
    n.into:  # enter the (stmts ...) wrapper
      while n.hasMore:
        if n.isTagLit:
          case globalTags.tags[n.cursorTagId]
          of "cmd":
            n.into:
              parseCommandDefinition(n, result)
          of "do":
            n.into:
              parseDoRule(n, result)
          else:
            quit "unknown statement: " & globalTags.tags[n.cursorTagId]
        else:
          quit "expected statement in .nif file, but found: " & $n.kind

  # `(inputsof cmd)` names a whole build phase; resolve it now that every node
  # is known. `findDependencies` turns the filenames into edges and links
  # each consumer to its phases' barriers.
  resolveInputsOf(result)

  # Find dependencies between nodes
  for i in 0..<result.nodes.len:
    findDependencies(result, i)

proc writeHelp() =
  echo """nifmake - Nimony build system

Usage:
  nifmake [options] <command> [file]

Commands:
  run <file.nif>        Execute the build graph
  makefile <file.nif>   Generate Makefile from build graph
  help                  Show this help
  version               Show version

Options:
  -j, --parallel[:N]    Parallel builds (for 'run'); :N caps at N processes
  -k, --keepgoing       Keep going after a command fails (for 'run'), skipping
                        what depends on it. The run still fails.
  --makefile:<name>     Output Makefile name (default: Makefile)
  --force               Force rebuild of all targets
  --rerun               Run every command regardless of staleness, but leave
                        the outputs' mtimes to the tools, so an interface file
                        that comes out unchanged still spares its dependents.
                        For a caller that knows the results are stale for a
                        reason no input mtime can express — e.g. nimony when
                        the compilation options changed. Not `(depfile)`
                        nodes: their outputs must be named by their command.
  --verbose             Show verbose output
  --lock:<file>         Guard every stale node by an OS lock on a byte of
                        <file>, so concurrent builds sharing outputs build
                        each shared node once and the rest in parallel.
  --base:<dir>          Use <dir> as base directory for `.args` files.
                        If not set, no `.args` files are processed.
  --progress[:LO:HI]    Show a live percentage indicator while building (only
                        on an interactive terminal; ignored with --verbose and
                        --report). The optional LO:HI range remaps the bar so a
                        caller running several builds can show one continuous
                        0..100% bar across them. Never closes the line.
  --done[:LO,HI]        Like --progress, but this run owns the line: when HI
                        is 100 it finishes with `[100%] done` and a newline.
  --profile             Print time and peak memory of executed commands to stderr.
  --report              Print machine-readable per-command invocation
                        counts to stdout, e.g.
                          nifmake-report nimsem=2 hexer=1 total=3
                        Used by the incremental-build regression test.

Examples:
  nifmake run build.nif
  nifmake makefile build.nif
  nifmake --makefile:build.mk makefile build.nif
"""
  quit(0)

proc writeVersion() =
  echo "nifmake " & Version
  quit(0)

proc printReport(profile: ProfileData) =
  ## Machine-readable summary of which commands actually executed during
  ## this nifmake invocation. One line on stdout, sorted by command name:
  ##   nifmake-report dceEmit=126 hexer=16 nifc=126 nimsem=121
  ## Zero-invocation runs print just `nifmake-report` (no entries) — that
  ## is the up-to-date signal used by the incremental-build regression
  ## test. Adds `total` as the sum across all commands.
  var entries = newSeq[(string, int)](profile.cmdStats.len)
  var i = 0
  var total = 0
  for cmd, data in profile.cmdStats.pairs:
    entries[i] = (cmd, data.count)
    inc i
    total += data.count
  entries.sort(proc(a, b: (string, int)): int = cmp(a[0], b[0]))
  stdout.write "nifmake-report"
  for (cmd, count) in entries:
    stdout.write " "
    stdout.write cmd
    stdout.write "="
    stdout.write $count
  stdout.write " total="
  stdout.write $total
  stdout.write "\n"

proc concurrentPeak(profile: ProfileData): tuple[kib, jobs: int] =
  ## Upper bound on the whole build's memory high-water mark: sweeps the node
  ## lifetimes and sums the peak RSS of everything alive at the same instant.
  ## Pessimistic on purpose -- a process only sits at its peak briefly, but the
  ## peaks are all `wait4` hands back, so this is the cheapest honest bound.
  ## Note that the `peak` column above is a single process, which is why this
  ## number can be much larger with `--parallel`.
  result = (0, 0)
  var events = newSeqOfCap[(int64, int)](profile.spans.len * 2)
  for s in profile.spans:
    events.add (s.start, s.kib)
    events.add (s.finish, -s.kib)
  # Ties must release before they acquire, otherwise a node that exits exactly
  # as its successor starts is counted twice.
  events.sort(proc (a, b: (int64, int)): int =
    result = cmp(a[0], b[0])
    if result == 0: result = cmp(a[1], b[1]))
  var cur = 0
  var live = 0
  for (_, delta) in events:
    cur += delta
    if delta > 0: inc live else: dec live
    if cur > result.kib: result = (cur, live)

proc fmtKiB(kib: int): string =
  if kib >= 1024 * 1024: formatFloat(kib / (1024 * 1024), ffDecimal, 1) & " GiB"
  else: $(kib div 1024) & " MiB"

proc printProfile(profile: ProfileData) =
  stderr.writeLine "\n--- nifmake profile ---"
  stderr.writeLine "  parse .nif:     ", profile.parseTime.formatFloat(ffDecimal, 3), "s"
  stderr.writeLine "  DAG setup:      ", profile.dagSetupTime.formatFloat(ffDecimal, 3), "s"
  stderr.writeLine "  executed commands:"
  var entries: seq[(string, CmdStats)] = @[]
  for cmd, data in profile.cmdStats.pairs:
    entries.add (cmd, data)
  entries.sort(proc(a, b: (string, CmdStats)): int = cmp(b[1].sec, a[1].sec))
  for (cmd, data) in entries:
    var line = "    " & cmd.alignLeft(12) & " " & data.sec.formatFloat(ffDecimal, 3).align(8) &
      "s  (" & $data.count & " invocations)"
    if data.peakKiB > 0:
      line.add "  peak " & fmtKiB(data.peakKiB) & " (" & data.peakLabel & "), avg " &
        fmtKiB(data.sumKiB div data.count)
    stderr.writeLine line
  let execTotal = profile.cmdStats.values.toSeq.foldl(a + b.sec, 0.0)
  stderr.writeLine "  exec total:     ", execTotal.formatFloat(ffDecimal, 3), "s"
  stderr.writeLine "  wall time:      ", profile.execWallTime.formatFloat(ffDecimal, 3), "s"
  let cp = concurrentPeak(profile)
  if cp.kib > 0:
    stderr.writeLine "  concurrent RSS: ", fmtKiB(cp.kib),
      " (upper bound, ", $cp.jobs, " jobs live)"
  if profile.heaviest.len > 0:
    stderr.writeLine "  heaviest nodes (peak RSS):"
    for h in profile.heaviest:
      stderr.writeLine "    ", fmtKiB(h.kib).align(9), "  ", h.cmdName.alignLeft(12), " ", h.label
  stderr.writeLine "---"

proc main() =
  var
    cmd = cmdHelp
    inputFile = ""
    outputMakefile = "Makefile"
    opt: set[CliOption] = {}
    baseDir = ""
    progressLo = 0
    progressHi = 100
    lockFile = ""

  var p = initOptParser(allowWhitespaceAfterColon = false)
  for kind, key, val in p.getopt():
    case kind
    of cmdArgument:
      case key.normalize
      of "help", "h": cmd = cmdHelp
      of "version", "v": cmd = cmdVersion
      of "run": cmd = cmdRun
      of "makefile": cmd = cmdMakefile
      else:
        if inputFile == "":
          inputFile = key
        else:
          quit "Too many arguments"

    of cmdLongOption, cmdShortOption:
      case key.normalize
      of "help", "h": writeHelp()
      of "version", "v": writeVersion()
      of "parallel", "j":
        opt.incl Parallel
        # `--parallel:N` / `-j:N` caps the scheduler at N live processes;
        # bare `--parallel` (no value) keeps the all-cores default. Without this
        # the value was discarded and the build ran on all cores, which OOMs
        # large projects (e.g. nimbus under `nim ic -d:icJobs:N`).
        if val.len > 0:
          try:
            gMaxJobs = parseInt(val)
          except ValueError:
            quit "invalid value for --parallel: " & val
          if gMaxJobs < 1: quit "--parallel value must be >= 1"
      of "makefile": outputMakefile = val
      of "force": opt.incl Force
      of "keepgoing", "k": opt.incl KeepGoing
      of "rerun": opt.incl Rerun
      of "verbose": opt.incl Verbose
      of "base": baseDir = val
      of "lock": lockFile = val
      of "profile": opt.incl Profile
      of "report": opt.incl Report
      of "progress", "done":
        opt.incl Progress
        if key.normalize == "done": opt.incl Done
        # Optional `--progress:LO:HI` / `--done:LO,HI` remaps the bar into a
        # sub-range so a multi-phase caller gets one continuous 0..100%
        # indicator.
        if val.len > 0:
          let parts = val.split({':', ','})
          if parts.len == 2:
            try:
              progressLo = parseInt(parts[0])
              progressHi = parseInt(parts[1])
            except ValueError:
              quit "invalid --" & key & " range: " & val
          else:
            quit "invalid --" & key & " range: " & val
      else:
        echo "Unknown option: --", key
        quit(1)

    of cmdEnd: discard

  case cmd
  of cmdHelp: writeHelp()
  of cmdVersion: writeVersion()
  of cmdRun:
    if inputFile == "":
      quit "Input file required for 'run' command"

    let parseStart = getMonoTime()
    var dag = parseNifFile(inputFile, baseDir)
    var locks = NodeLocks(file: nil)
    if lockFile.len > 0:
      # Outputs that other builds share, see `NodeLocks`. A nested build that
      # one of our commands starts (Nimony's compile-time evaluation) takes
      # the locks of its own nodes. Should it need the node whose command
      # started it, it fails instead of waiting for us: see `HeldEnv`.
      if {Force, Rerun} * opt == {} and not anyStale(dag): return
      locks = openNodeLocks(lockFile)
    if Profile in opt or Report in opt:
      var profile = ProfileData()
      profile.parseTime = toSeconds(getMonoTime() - parseStart)
      let ok = runDag(dag, opt, locks, addr profile, progressLo, progressHi)
      if Profile in opt: printProfile(profile)
      if Report in opt: printReport(profile)
      if not ok: quit 1
    else:
      if not runDag(dag, opt, locks, nil, progressLo, progressHi):
        quit 1
    if locks.file != nil: close locks.file

  of cmdMakefile:
    if inputFile == "":
      quit "Input file required for 'makefile' command"

    let dag = parseNifFile(inputFile, baseDir)
    generateMakefile(dag, outputMakefile)
    echo "Generated: ", outputMakefile

when isMainModule:
  main()
  dumpVfsProfile("nifmake")
