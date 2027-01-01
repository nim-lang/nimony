# Nimony

Nimony is a new Nim implementation that is in heavy development. The goal is a production-ready compiler this year, for projects that can live with the documented feature set -- don't assume Nim 2's feature set! Read what is available first!

## Website

https://nim-lang.github.io/nimony-website/

## Highlights

- Incremental recompilations.
- Fully parallel builds.
- No forward declarations for procs and types required.
- Type-checked generics.
- Unified concurrency and parallelism model via continuations, so-called [passive procs](doc/passive_procs.md).
- Good editor support.

Read more about the [design philosophy](https://nim-lang.org/araq/nimony.html).


## Installation

On Linux (x86_64, arm64) and macOS (Apple silicon):

```
curl -fsSL https://raw.githubusercontent.com/nim-lang/nimony/master/tools/install.sh | sh
```

On Windows (x86_64), in PowerShell:

```
irm https://raw.githubusercontent.com/nim-lang/nimony/master/tools/install.ps1 | iex
```

This installs the latest release into `~/nimony-releases/<version>` and prints how to put it on your `PATH`. On Linux and macOS that is one line for your shell's startup file, `. ~/nimony-releases/path.sh`; on Windows it is a PowerShell command. The installer itself edits no startup files and no registry entries. You need a C compiler for the C backend, and `curl`, which Windows includes.

For example, `hastur install 6.0.2` switches to another version, downloading it if need be; `hastur install latest` updates. On Windows it prints the command that changes the `PATH` accordingly. To use a version in the current shell only, run `. ~/nimony-releases/<version>/activate.sh` (on Windows `activate.ps1` or, in cmd, `activate.bat`); `deactivate` undoes it. To uninstall, delete `~/nimony-releases` and the `PATH` entry.


### From source

Clone Nimony and build with `hastur`:

```
git clone https://github.com/nim-lang/nimony.git
cd nimony
nim c -r src/hastur/hastur build all
```

This builds the compiler and all supporting tools into `bin/`. Add `bin/` to your `PATH` to use the compiler and tools.


## First program

`echo` lives in `std/syncio`, so the hello world program is:

```nim
import std/syncio

echo "hello, world"
```

Compile and run:

```
bin/nimony c -r hello.nim
```


## Standard library

The stdlib source is in [lib/std/](lib/std/) and is designed to be read directly — Nim is readable enough that type signatures often suffice as documentation.

For the parts where signatures aren't enough — behavioral contracts, performance traps, design rationale — there is a curated [**Standard Library Guide**](doc/stdlib.md).

The [examples/](examples/) directory contains runnable Nim files that serve as both usage examples and tests. Run them with `hastur examples`.


## Language manual

The [language manual](doc/language.md) covers syntax, semantics, and the type system.
