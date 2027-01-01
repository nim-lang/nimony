## Installs what `hastur package` made with the install script of the host and
## uses it, in an environment that has neither Nim nor a checkout:
##   testrelease <version> <package dir> <install script> <empty work dir>
## Run by `.github/workflows/release.yml`.

import std / [os, osproc, strutils]

proc run(cmd: string) =
  echo "> ", cmd
  let code = execCmd(cmd)
  if code != 0: quit "FAILURE (exit code " & $code & "): " & cmd

proc main =
  if paramCount() != 4:
    quit "usage: testrelease <version> <package dir> <install script> <empty work dir>"
  let version = paramStr(1)
  let packages = absolutePath(paramStr(2))
  let script = absolutePath(paramStr(3))
  let work = absolutePath(paramStr(4))

  # The layout of GitHub's releases.
  let releases = work / "releases"
  for d in ["latest", "v" & version]:
    let dest = if d == "latest": releases / d / "download" else: releases / "download" / d
    createDir dest
    for f in walkFiles(packages / "*"): copyFile f, dest / f.extractFilename
  let home = work / "new home" # a space must not hurt
  createDir home / "project"
  setCurrentDir home / "project"
  writeFile "hello.nim", """
import std/[syncio, json]
echo "hello from an installed Nimony"
"""

  when defined(windows):
    let ccDir = findExe("gcc").parentDir
    let sys = getEnv("SystemRoot") / "System32"
    putEnv "USERPROFILE", home
    putEnv "LOCALAPPDATA", home / "cache"
    let sh = sys / "WindowsPowerShell" / "v1.0" / "powershell.exe -NoProfile -ExecutionPolicy Bypass -File "
  else:
    let sys = "/usr/bin:/bin:/usr/sbin:/sbin"
    var names: seq[string] = @[]
    for name, _ in envPairs(): names.add name
    for name in names: delEnv name
    putEnv "HOME", home
    let sh = "/bin/sh "
  putEnv "NIMONY_RELEASES", "file://" & (when defined(windows): "/" else: "") & releases.replace('\\', '/')
  putEnv "PATH", sys

  run sh & quoteShell(script) & " " & version
  let root = home / "nimony-releases"
  let bin = root / version / "bin"
  when defined(windows):
    putEnv "PATH", bin & PathSep & sys
  else:
    # What the startup file does; twice, as in a nested shell.
    let dot = ". " & quoteShell(root / "path.sh")
    let (path, code) = execCmdEx(dot & " && " & dot & " && printf %s \"$PATH\"")
    if code != 0 or path.strip() != bin & PathSep & sys:
      quit "FAILURE: path.sh sets PATH to: " & path
    putEnv "PATH", path.strip()
  for kind, f in walkDir(home, relative = true):
    if f == ".nimony" or kind in {pcLinkToDir, pcLinkToFile}: quit "FAILURE: unexpected " & f
  for kind, f in walkDir(root, relative = true):
    if f.startsWith(".") or kind in {pcLinkToDir, pcLinkToFile}: quit "FAILURE: unexpected " & f
  run "nimony n -r hello.nim"
  run "hastur install " & version
  when defined(windows): putEnv "PATH", getEnv("PATH") & PathSep & ccDir
  run "nimony c -r hello.nim"

main()
