## `pnak` reads the `requires` forms that Nimble accepts: `#head`,
## `?subdir=<dir>` and `name[feature]`. It says so when it skips one, and a
## `pnak.nif` lockfile yields the same paths as the `.nimble` it came from.
##
## Run manually:
##   hastur build pnak
##   nim c -r tests/pnak/tnimblecompat.nim

import std / [os, osproc, strutils, syncio, assertions]

const
  PnakBin = "bin" / "pnak"

proc sh(cmd, cwd: string) =
  let (output, code) = execCmdEx(cmd, workingDir = cwd)
  doAssert code == 0, cmd & "\n" & output

proc toFileUrl(p: string): string =
  var path = p.absolutePath.replace('\\', '/')
  if not path.startsWith('/'): path = "/" & path
  result = "file://" & path

proc writePackage(dir, name: string) =
  createDir dir / "src"
  writeFile dir / name & ".nimble", "version = \"0.1.0\"\nsrcDir = \"src\"\n"
  writeFile dir / "src" / name & ".nim", ""

proc commitAll(dir: string) =
  sh "git init -q -b master", dir
  sh "git add -A", dir
  sh "git -c user.email=t@example.com -c user.name=t commit -q -m init", dir

type
  Project = object
    pnak, dir: string

proc run(p: Project; command: string): (string, int) =
  execCmdEx(quoteShell(p.pnak) & " --offline " & command, workingDir = p.dir)

proc pnak(p: Project; command: string): string =
  let (output, code) = p.run(command)
  doAssert code == 0, "pnak " & command & "\n" & output
  result = output

proc setNimble(p: Project; content: string) =
  removeDir p.dir
  createDir p.dir
  writeFile p.dir / "myapp.nimble", "version = \"0.1.0\"\n" & content

proc paths(p: Project): seq[string] =
  result = @[]
  for line in lines(p.dir / "nimony.paths"):
    if line.len > 0 and not line.startsWith("#"): result.add line

proc main() =
  let pnak = absolutePath(PnakBin.addFileExt(ExeExt))
  doAssert fileExists(pnak),
    "pnak binary not found at " & pnak &
    "; build it first with `hastur build pnak`"

  let testRoot = absolutePath("tests" / "pnak" / "_workdir_nimblecompat")
  removeDir testRoot
  createDir testRoot
  defer: removeDir testRoot

  let single = testRoot / "single"
  writePackage single, "single"
  commitAll single
  let multi = testRoot / "multi"
  writePackage multi / "one", "one"
  writePackage multi / "nested" / "two", "two"
  commitAll multi
  let singleUrl = toFileUrl(single)
  let multiUrl = toFileUrl(multi)
  let p = Project(pnak: pnak, dir: testRoot / "project")

  # `#head` is the default branch, for a new clone and for an existing one.
  p.setNimble "requires \"" & singleUrl & "#head\"\n"
  discard p.pnak("fetch")
  discard p.pnak("fetch")
  doAssert p.paths == @["deps/single/src"], $p.paths

  # Two packages in one repository; the lockfile keeps them apart, and keeps
  # the project's own srcDir.
  p.setNimble "srcDir = \"src\"\nrequires \"" & multiUrl & "?subdir=one\", \"" &
    multiUrl & "?subdir=nested/two#master\"\n"
  let expected = @["src", "deps/multi-nested-two/nested/two/src",
                   "deps/multi-one/one/src"]
  discard p.pnak("fetch")
  doAssert p.paths == expected, $p.paths
  discard p.pnak("pin")
  removeFile p.dir / "nimony.paths"
  doAssert "using lockfile" in p.pnak("fetch")
  doAssert p.paths == expected, $p.paths

  # A subdir must exist, and inside the clone.
  for (subdir, msg) in [("../single", "refusing subdir"),
                        ("/tmp", "refusing subdir"),
                        ("missing", "no such subdir")]:
    p.setNimble "requires \"" & multiUrl & "?subdir=" & subdir & "\"\n"
    let (output, code) = p.run("fetch")
    doAssert code != 0 and msg in output, output

  # Features and conditional requirements are reported. A `feature` block that
  # nobody asked for is optional, so it is not.
  p.setNimble "requires \"" & singleUrl & "[tls, extra] >= 0.1\"\n" & """
when defined(linux):
  requires "a"
elif defined(windows):
  requires("b")
feature "tls":
  requires "c"
"""
  let output = p.pnak("fetch")
  doAssert p.paths == @["deps/single/src"], $p.paths
  doAssert "ignoring the features [tls, extra] of single" in output, output
  doAssert "skipping 2 conditional `requires`" in output, output

  p.setNimble "feature \"tls\":\n  requires \"c\"\n"
  doAssert "warning" notin p.pnak("fetch")

  echo "OK: pnak Nimble compatibility test passed"

when isMainModule:
  main()
