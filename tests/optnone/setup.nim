## Custom runner for `--opt:none`: the generated C must keep every call. The program's
## output is the same either way, so the calls are counted in the C file. The default
## build is the control: there the inliner has to flatten them.
import std / [os, osproc, strutils]

proc arg(name: string): string =
  let prefix = "--" & name & ":"
  for p in commandLineParams():
    if p.startsWith(prefix): return p[prefix.len .. ^1]
  result = ""

let dir = if arg("dir").len > 0: arg("dir") else: "tests/optnone"
let bindir = if arg("bindir").len > 0: arg("bindir") else: "bin"
let cachedir = if arg("cachedir").len > 0: arg("cachedir") else: "nimcache"
let nimony = quoteShell(bindir / "nimony".addFileExt(ExeExt))
var failures = 0

proc check(name, options: string; expected: int) =
  let cache = cachedir / "optnone" / name
  removeDir cache
  let cmd = nimony & " c -r --silentMake --nimcache:" & quoteShell(cache) & " " &
            arg("forward") & " " & options & " " & quoteShell(dir / "deps" / "toptnone.nim")
  let (output, code) = execCmdEx(cmd)
  var calls = 0
  for f in walkDirRec(cache):
    if f.endsWith(".c"): calls += readFile(f).count("= inner_0_")
  if code == 0 and output.strip.endsWith("35") and calls == expected:
    echo "SUCCESS tests/optnone: ", name, " has ", calls, " calls"
  else:
    echo "FAILURE: ", cmd, "\n", output, "\n", calls, " calls, expected ", expected
    inc failures

check "none", "--opt:none", 2
check "default", "", 0
if failures > 0: quit 1
