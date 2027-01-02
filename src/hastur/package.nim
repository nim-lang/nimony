## `hastur package`: the release archive that `tools/install.sh`,
## `tools/install.ps1` and `hastur install <version>` download. It holds what an
## installed Nimony needs at run time, which is more than the binaries: the
## stdlib imports modules of `src/`, plugins and macros are compiled against
## them, the validator reads `doc/tags.md` and `-d:useMimalloc` compiles
## `vendor/mimalloc`.

import std / [syncio, os, osproc, strutils]
import context, deps, install
import ".." / lib / nimversion

const
  ReleaseTools = ["nimony", "nimsem", "shoggoth", "lengc", "nifler", "nifler2",
                  "nifmake", "niflink", "validator", "dagon", "pnak", "arkham",
                  "nifasm", "jorogumo", "hastur"]
    ## `build all`, plus jorogumo for `nimony j`/`nimony w` and hastur itself.

proc copyInto(file, dest: string) =
  createDir (dest / file).parentDir
  copyFileWithPermissions(file, dest / file)

proc copyTracked(dir, paths, dest: string) =
  ## Copy what git tracks: a used checkout also holds build leftovers.
  let (files, code) = gitIn(dir, "ls-files -- " & paths)
  if code != 0 or files.len == 0:
    quit "hastur package: cannot list the files of " & dir & "\n" & files
  for f in files.splitLines():
    if f.len > 0: copyInto(if dir == ".": f else: dir / f, dest)

proc packageCmd*(args: seq[string]) =
  ## Package the toolchain in `bin/` as `<outdir>/nimony-<version>-<platform>.tar.gz`
  ## and a `.sha256` file, plus the `hastur-<platform>` that the install scripts
  ## start with. Builds nothing.
  if args.len > 1: quit "`package` takes at most one directory"
  let outDir = if args.len == 1: args[0] else: "."
  let platform = hostPlatform()
  let name = archiveName(Version, platform)
  let staging = "nimcache_static" / "package"
  let root = staging / Version
  removeDir staging
  createDir root / "bin"
  createDir outDir

  for t in ReleaseTools:
    let exe = t.addFileExt(ExeExt)
    if not fileExists(binDir() / exe):
      quit "hastur package: " & binDir() / exe & " is missing; run `hastur build all` and `hastur build jorogumo`"
    copyFileWithPermissions(binDir() / exe, root / "bin" / exe)
  copyTracked(".", "src lib doc README.md license.txt", root)
  copyTracked("vendor" / "mimalloc", "src include LICENSE", root)
  # git-ignored, but part of the stdlib
  syncNimRuntime()
  for kind, f in walkDir(NimRuntimeDir):
    if kind == pcFile: copyInto(f, root)
  writeFile(root / ReleaseMarker, Version & " " & platform & "\n")

  let archive = outDir / name
  # A bare file name, as GNU tar takes the `C:` of a path for a host name.
  let (output, code) = execCmdEx("tar -czf " & name & " " & Version, workingDir = staging)
  if code != 0: quit "hastur package: cannot create " & name & "\n" & output
  moveFile(staging / name, archive)
  writeFile(archive & ".sha256", sha256File(archive) & "  " & name & "\n")
  copyFileWithPermissions(binDir() / "hastur".addFileExt(ExeExt), outDir / installerName(platform))
  removeDir staging
  echo archive
