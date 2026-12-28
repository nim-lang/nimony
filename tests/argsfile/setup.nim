## Custom runner for a main module named without a directory: `nimony c
## targsfile.nim`, started in `deps/`, must read `deps/nimony.args` like
## `nimony c ./targsfile.nim` does (#2972). And an `nimony.args` in the command
## line syntax it had before it was NIF is an error, not ignored (#3713).
import std / [os, osproc, strutils]

proc arg(name: string): string =
  let prefix = "--" & name & ":"
  for p in commandLineParams():
    if p.startsWith(prefix): return p[prefix.len .. ^1]
  result = ""

let dir = if arg("dir").len > 0: arg("dir") else: "tests/argsfile"
let bindir = if arg("bindir").len > 0: arg("bindir") else: "bin"
let cachedir = if arg("cachedir").len > 0: arg("cachedir") else: "nimcache"
let forward = arg("forward")

let nimony = absolutePath(bindir / "nimony".addFileExt(ExeExt)).quoteShell

proc compile(subdir, file: string): (string, int) =
  let cmd = nimony & " c -r --silentMake --nimcache:" &
            quoteShell(absolutePath(cachedir / "argsfile")) & " " & forward & " " & file
  let (output, code) = execCmdEx(cmd, workingDir = dir / subdir)
  result = (cmd & "\n" & output, code)

proc check(ok: bool; name, output: string) =
  if ok:
    echo "SUCCESS tests/argsfile: ", name
  else:
    echo "FAILURE tests/argsfile: ", name, "\n", output
    quit 1

block:
  let (output, code) = compile("deps", "targsfile.nim")
  check code == 0 and output.strip.endsWith("args file read"),
    "nimony.args next to targsfile.nim", output

block:
  let (output, code) = compile("oldsyntax", "toldsyntax.nim")
  check code != 0 and output.contains("nimony.args(2) Error: ") and
    output.contains("write `define foo`"), "nimony.args in the old syntax", output
