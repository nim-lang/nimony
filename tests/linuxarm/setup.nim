## std/posix off x86: sem-check a std/os program for Linux and Android on
## 32-bit ARM and for FreeBSD on arm64, without a cross C compiler.
import std/[os, strutils]

proc arg(name: string): string =
  let prefix = "--" & name & ":"
  for p in commandLineParams():
    if p.startsWith(prefix): return p[prefix.len .. ^1]
  result = ""

let root = currentSourcePath().parentDir.parentDir.parentDir
let bindir = if arg("bindir").len > 0: arg("bindir") else: "bin"
let nimony = (bindir / "nimony".addFileExt(ExeExt)).quoteShell
let probe = (root / "tests" / "linuxarm" / "probe.nim").quoteShell

for (targetOS, cpu) in [("linux", "arm"), ("android", "arm"), ("freebsd", "arm64")]:
  let cache = root / "nimcache_static" / "linuxarm" / targetOS
  createDir(cache)
  let log = cache / "check.log"
  let command = nimony & " --os:" & targetOS & " --cpu:" & cpu & " --nimcache:" &
                cache.quoteShell & " check " & probe
  if execShellCmd(command & " > " & log.quoteShell & " 2>&1") != 0:
    quit "FAILURE: " & command & "; see " & log
echo "linux/arm, freebsd/arm64 std/posix: check passed"

# Const-eval fallback for same-OS cross-CPU targets: the evaluator is
# host-built, so checking must succeed without an emulator for the target.
let constProbe = (root / "tests" / "linuxarm" / "constevalprobe.nim").quoteShell
for cpu in ["arm", "arm64"]:
  let cache = root / "nimcache_static" / "linuxarm" / ("consteval-" & cpu)
  createDir(cache)
  let log = cache / "check.log"
  let command = nimony & " --os:linux --cpu:" & cpu & " --nimcache:" &
                cache.quoteShell & " check " & constProbe
  if execShellCmd(command & " > " & log.quoteShell & " 2>&1") != 0:
    quit "FAILURE: " & command & "; see " & log
echo "linux/arm, linux/arm64 const-eval: check passed"
