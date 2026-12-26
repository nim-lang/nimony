# Incremental compilation

`nimony c` runs two `nifmake` builds over files in the nimcache: the
frontend (parse, sem) and the backend (hexer, DCE, codegen, C compiler,
link). Everything that makes a rebuild cheap follows from a handful of rules
about which files a node writes and which files a node depends on. This
document states them.

## How nifmake decides

nifmake knows files, nothing else. A node runs when

* one of its outputs is missing, or
* one of its inputs is newer than its *freshest* output, and that input is
  not a file this nifmake run *bumped* (below).

It never looks at a tool's flags or at file contents. Two consequences
shape everything below: what a tool does to an output's mtime is the only
way it can tell nifmake "this did not change", and an option that is not a
file is invisible to it.

## Rule 1: a tool writes an output only when it changed

A tool may write an output only when its content changed (`OnlyIfChanged`,
`vfsWriteIfChanged`); its consumers then do not run again for it. When a
run left every output of its node untouched, nifmake itself records that the
node ran: it sets the outputs' mtimes to the newest mtime among the node's
inputs, as it read them before the run, and remembers those files as
**bumped** for the rest of the run. A consumer whose only newer inputs are
bumped files does not run either: nifmake bumps its outputs the same way,
and so on downstream. After a build every output is at least as new as its
inputs, and no node ran on the input contents of its previous run.

Without the bump, keeping an old mtime saves work downstream once, but the
node's input is newer than its output for good: the node runs again on every
later build and finds the same content again. And bumping to the current
time instead would hide a source saved while the tool ran; the inputs' own
mtime does not. Bumping uses nanosecond timestamps (`utimensat`), the grain
nifmake compares with.

The bumped set lives in one nifmake run. A file bumped by the frontend's
nifmake looks newer to the backend's, whose consumer of it runs: wasted
work, not a wrong build.

## Rule 2: sparing goes through interface files

Not rerunning the modules that use a changed module is the job of
**interface files**: small files next to a main output that hold exactly the
part of it that OTHER modules read. Most runs that change a module change
its main output, but its interface only when the declarations other modules
see changed, so the interface's old mtime spares everything that depends on
it.

The other modules depend on the interface, never on the main output.

| main output | interface | written by | read by other modules' |
|---|---|---|---|
| `M.s.nif` | `M.s.idx.nif` | `nimsem` | `nimsem`, `hexer` |
| `<main>.dce.nif` | `M.live.nif` (one per module) | `dceLive` | `dceEmit` of that module |
| `M.c.nif` | `M.c.idx.nif` | `dceEmit` | `lengc`, `arkham` |
| `M.oc.nif` | `M.oc.idx.nif` | `optimize` (Shoggoth) | `lengc`, `arkham` |

* `M.s.idx.nif` is the module's index plus a checksum of its declarations
  and of the bodies an importer reads: those of `.inline` and generic procs,
  templates, macros and iterators (`nifindexes.createIndex`). Private
  declarations count too, because an exported generic or template can expand
  into any of them in the importer. It also covers the checksums of every
  module `M` imports: an importer of `M` reads their declarations, through
  `M`'s re-exports and through the generics, inline procs and templates of
  `M` that it instantiates, while its nimsem node depends only on `M`'s
  interface. Instantiating `M.f[T]` whose body calls `N.g` compiles that call
  in the importer, so a changed `N.g` (a dropped `.requires`, say) must
  re-sem it. A changed body of a non-inline, non-generic proc leaves it
  alone, so no importer is re-semmed.
  The index also says how `M` is initialized (`nifindexes.InitProcInfo`):
  `(initcalls S*)` when `M` has an init proc, which calls the init procs of
  `S*`; `(initforwards S*)` when `M` has no startup code and so no init proc,
  and whoever would call it calls those of `S*` instead (#3540). A module's
  importers read it there, so a module that gains or loses startup code
  re-sems them.
* `M.live.nif` is the module's share of the whole-program DCE result.
  `dceLive` reads every module's `.x.nif` and runs whenever one of them
  changed; the live files it writes change only for the modules whose live
  set did. `<main>.dce.nif`, a summary written on every run, is the node's
  main output.
* `M.c.idx.nif` and `M.oc.idx.nif` hold a digest (`lib/lengiface.nim`) of
  everything in the Leng file except the bodies of non-inline procs: types,
  globals, constants, string literals, proc signatures and the bodies of
  `.inline` procs, which `lengc` emits into every translation unit that calls
  them. That is what `lengc` and `arkham` read from another module, by
  loading the declaration of a foreign symbol out of its owner's file. Every
  codegen node depends on every module's interface (`(inputsof dceEmit
  ".c.idx.nif")`), because the owner of a symbol, a deduplicated string
  literal for example, is not predictable from the import graph.

The `.c` and `.ll` files are written only when they change too: their
lengc node depends on every module's interface, so a changed interface runs
every lengc node, and most of them reproduce their file byte for byte. The
C compiler of such a module does not run (rule 1). The other main outputs
are rewritten on every run: `.p.nif`, `.p.deps.nif`, `.s.nif`,
`.s.deps.nif`, `.x.nif`, `.c.nif`, `.oc.nif`, `.asm.nif`, objects,
executables.

What a change costs, then:

* `touch`, or an edit that changes nothing sem sees: the module's own chain
  runs once (sem, hexer, emit, codegen, C compiler, link); its interface
  files spare every other module.
* A changed body of a non-inline, non-generic proc: the same, one
  translation unit.
* A changed `.inline` or generic body, or a changed declaration: every
  importer is re-semmed, and
  every module that reads the changed declaration is compiled again.

## Rule 3: the driver's own files are sources

Files that nimony writes *before* it runs a build, as opposed to files a node
writes, are sources to nifmake. They are written only when they change, like
a programmer saves a file only when it was edited: the link manifest
(`<main>.linkmanifest.nif`) and Nim's imported configuration (`.cfg.nif`).

The driver also parses each module before the frontend build, to discover
the import graph. It compares mtimes at nanosecond resolution, as nifmake
does; in whole seconds, a source written in the same second as its `.p.nif`
would look older than it and be parsed on every build. A project module's
parse names its file relative to the CWD (`--portablePaths`), and `include`,
`slurp` and `.compile` resolve against that name, so the CWD is in the
parse's name (`semos.parsedPath`): a build started elsewhere with the same
nimcache makes a parse of its own.

## Rule 4: options are memos

Defines, `--opt`, `--cc`, the target and so on change what the tools
produce, and nifmake cannot see them. The driver keeps a **memo** of the
options artifacts were made with, and remakes them when the build's options
differ. A memo must describe exactly the artifacts the build that reads it
can remake: a build remakes only its own modules, so a memo of everything
in the nimcache would be rewritten by a build that left other modules as
another build made them.

* The frontend's memo is per module: the `(optionkey …)` entry of
  `M.s.deps.nif`, a digest of everything sem reads (defines, `--mm`, cycles,
  bits, cpu, os, `--app`, the C compiler's name, the check flags,
  `--inlineframes`). A module outside the stdlib cache also records the
  current directory and the search paths, which name it and the modules its
  `.s.nif` refers to (`modnames.moduleSuffix`), so a module recorded under
  another directory or other search paths is semchecked again. The driver passes the digest to nimsem, which records
  it with the module's other outputs. When a module's entry differs from the
  build's digest, the driver gives the module's node an input written now,
  `M.s.nif.resem`, as it does when the module last ran in the other
  `isMainModule` role, so the module is semchecked again. It touches no
  output: other builds' nimsems may be writing or reading them (the stdlib
  cache's, below). Its `.s.idx.nif` stays: an interface that comes out the
  same still spares the importers. `M.s.deps.nif` is an output of the node,
  so a module without one, from a sem that failed or was killed before it
  recorded, is semchecked again by nifmake. Compile-time evaluation's
  program builds are passed the outer build's options, so they compute the
  same digest for the stdlib's modules, which is all they share with it.
* `<nimcache>/<backend>/<main>/config.nif` is the backend's memo: the
  frontend's key plus `--opt`, the x86 level (`--cpuExtension:x86v3`),
  the C compiler and linker, `--passC`/`--passL` and `.passc` pragmas,
  `--layout`, `--browser`. One file is enough here,
  because only this main module's builds write this directory. The shared
  `<backend>/M.x.nif` follows its `.s.nif` by mtime: every option hexer
  takes is part of the frontend's key. When the memo differs, the driver
  passes `--rerun` to the backend's nifmake, which runs every node of the
  build but leaves mtimes to the tools, so unchanged interface files still
  spare their dependents. Since the memo contains the frontend's key, a
  changed define reruns the backend too, even when the sem results came out
  the same, and even when another main module's build was the one that
  changed them. The driver removes a mismatched memo before it runs the
  backend and writes the new one only on success. A failed or interrupted
  build may already have overwritten some outputs, so even a retry with
  the old options has to rerun the backend.

Neither memo is an input of any node: an mtime cannot express "already built
against this", and a file that every node depended on kept nodes stale
whenever their outputs legitimately came out the same.

## The nimcache layout

```
<nimcache>/
  M.<cwd>.p.nif,           nifler (shared by every main and backend
  M.<cwd>.p.deps.nif       started in one directory, `<cwd>` its hash)
  M.s.nif, M.s.idx.nif,    nimsem (shared by every main and backend);
  M.s.deps.nif             .s.deps.nif holds the frontend memo
  <main>.build.nif         the frontend build
  c/  l/  n/  w/  j/       one directory per backend, named by its command
    M.x.nif                hexer, for every module but the main one
    <main>.final.build.nif the backend build
    <main>/                everything specific to this main module:
      config.nif           backend memo
      <main>.x.nif         hexer with --isMain
      <main>.dce.nif,      dceLive
      M.live.nif
      M.c.nif, M.c.idx.nif dceEmit
      M.oc.nif, ...        optimize, lengc/arkham, executable
      M.o, cc.keys         C/LLVM objects and the object reuse memo
```

A change of compiler flags reruns the backend, but only for the modules
still in the program. A module dropped for that build might return later
with its generated `.c` or `.ll` unchanged. The per-main `cc.keys` records
the compiler command key and the modules seen since that key last changed.
Before adding a module to the list the driver removes its generated object,
so even a failed build cannot leave an object from a different configuration
under the new key. The paths stay stable between `-fprofile-generate` and
`-fprofile-use`, as required by GCC. Shared `.compile` objects are separate.

A backend's artifacts depend on the backend itself — hexer runs with or
without `--native` — and nifmake cannot see that. With one directory per
backend, switching from `nimony c` to `nimony n` and back finds each
backend's files as it left them, and a sub-compile with another backend in
the same nimcache (`nimony n` builds compile-time helpers with the C
backend) cannot replace the outer build's files.

## The stdlib cache

A module of the toolchain itself, anything under its `lib/` or `src/` (the
stdlib imports compiler modules: `std/macros` the parser, a `{.plugin.}` the
plugin API), is a **stdlib module**: its frontend
artifacts and its `.x.nif` are not in the build's nimcache but in a cache
that every build with the same options shares:

```
<root>/<toolchain hash>/<bin dir>/<frontend key>/
  M.p.nif, M.s.nif, ...     as in a nimcache, stdlib modules only
  <hash>.build.nif          the stdlib's part of a stage, named by content
  lock                      held by whoever builds here
  <backend>-<opt key>/
    M.x.nif                 hexer
```

The frontend key (`deps.addFrontendKey`, plus `--compat`, `--noSystem` and
`--keepsemtree`) names the directory, so that cache needs no memo. The bin dir is in the path because tools of different builds
of the compiler (the boot stages) make different artifacts. The root is
`<user cache dir>/nimony/stdlib`, or the directory `--stdcache:DIR` names;
every build the build starts (a compile-time evaluation's program, a plugin,
a macro's host) keeps its stdlib under the same root (passed on as `--stdcache`), in
the directory of its own options. The objects of `.compile` pragmas are shared
in `<root>/nimcache_static/` when `--stdcache` gives the root. Within one bin
dir, the tools themselves are inputs of the stdlib's nodes: a rebuilt
`nimsem` or `shoggoth` reruns them, as does a rebuilt parser.

Each stage first runs the stdlib's nodes in a build file of their own, with
`nifmake --lock`, then the build's own nodes, which only read the stdlib's
outputs. nifmake takes the lock only when something is stale, so concurrent
builds (the parallel test suite) that find the stdlib current never wait for
one another. A nested build that holds the same key, such as a
compile-time evaluation inside a locked stdlib build, runs under its
ancestor's lock (`NIFMAKE_HELD_LOCKS`): the OS lock belongs to the ancestor,
which would otherwise wait for its own child. Tools write every output by
rename, and so does the parsing the driver does itself while it walks the
graph (`semos.runParser`), whatever parser binary it runs: a build that read
the cache without the lock never sees half a file. The root module is never a
stdlib module: it is compiled as the main module, which a shared artifact
cannot be. A stdlib module importing a module outside the toolchain is an
error. Its shared `.s.nif` would depend on one build's sources. A
compile-time evaluation's program imports `std/writenif`, so that module is
part of the program's graph and rebuilt when stale like every other.

A compile-time evaluation's programs are built in a nimcache of the
evaluating module's own, `<nimcache>/M.eval/` (`semos.evalCacheDir`), as a
macro plugin's are in `<stem>.host`: the program's build runs while the
build around it goes on, and in that build's nimcache two modules evaluating
at once hexed the module they both import into the same `.x.nif`. The
program's stdlib is in the stdlib cache, under its lock, except for a stdlib
module's evaluation: that runs under the lock its ancestor holds, while the
ancestor goes on semchecking other stdlib modules, among them
`std/writenif`'s imports. Such a program's stdlib is in `M.eval/` itself
(`--stdcachedir`), which only the evaluating module's nimsem writes; its own
sub-builds keep the user's root (`--stdcache`).

Builds started from any directory share the stdlib cache, so nothing in it
depends on the directory a build was started from:

- A stdlib module's name is the same in every build (`semos.moduleSuffix`):
  a file of `lib/` or `src/lib/` is named relative to it, the rest of
  `src/` relative to `src/`, whatever the CWD and the build's search paths.
  The `.s.nif` of a stdlib module names the modules it imports.
- Every path stored in a stdlib module's artifacts is absolute
  (`semos.inStdcache`): the line information of its `.p.nif` (nimony runs
  the parser without `--portablePaths`), and with it that of its `.s.nif`
  and `.x.nif`, the paths of its imports in its `.s.nif` and the files of
  its `.compile`, `.build` and `.bundle` pragmas. `include` resolves
  against the path in the line information, and a stdlib module's sem
  node can run in a build started elsewhere than the one that parsed it.
  A diagnostic still prints such a path relative to the CWD when it is
  under it (`reporters.shortenDir`).
- A stdlib plugin is compiled in a nimcache of its own inside the stdlib
  cache (`semos.buildPluginInto`). Its source is the root of that build, so
  it is no stdlib module there, but its parse is shared all the same and
  stores an absolute path like theirs (`deps.FilePair.sharedParse`). The
  parser is an input of that parse too: a rebuilt parser redoes a parse an
  older one left relative to its build's directory.

nimsem and hexer find a module in the
stdlib cache first (`programs.suffixToNif`, `--stdcachedir`), then next to the
main module.

## Known cost: the optimizer

Shoggoth's inter-module inliner and its function summaries read any proc
body of any module, so an `optimize` node depends on every module's full
`.c.nif`, not on its interface. With `--opt:speed`/`--opt:size` (and
`-d:release`), a changed proc body therefore reruns every `optimize` node
and every module's `lengc` after it; the C compiler runs only where the `.c`
came out different (rule 1).
