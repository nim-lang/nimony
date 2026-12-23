#
#           nifexec — the "execute" step of the native backend
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#

## Runs a natively compiled program and replaces its code while it runs.
##
##   nifexec run [--build:CMD] main.asm.nif [-- program arguments]
##   nifexec reload main.asm.nif
##
## `run` links the program with nifasm's `--live-state`, starts it as a traced
## child and waits. `reload`, from another terminal (or an agent), makes it run
## CMD — the `nimony n` that brings the `.asm.nif` files up to date — then
## `nifasm --live-patch`, and write the result into the child. `reload` prints
## what happened and exits with 0 (applied), 3 (refused: the program runs on,
## unchanged) or 1 (the build failed: ditto).
##
## The program itself is not involved: no agent thread, no table of pointers, no
## writable code page. It is stopped while it is written to. All a proc contributes
## is the nop it starts with. How to do that is up to `child_linux` and
## `child_macos`.

import std / [tables, os, osproc, strutils, monotimes, times, syncio]
when defined(linux) and defined(amd64): import child_linux
elif defined(macosx) and defined(arm64): import child_macos
else: {.error: "nifexec is implemented for Linux x86-64 and macOS arm64 only".}

type
  OldCode = object
    ## A superseded version of a proc.
    start, stop: uint64
    digest, name: string
  Patch = object
    ## What `nifasm --live-patch` wrote, see `image/writelive`.
    writes: seq[(uint64, seq[byte])]
    jumps: seq[(uint64, uint64)]
    old: seq[OldCode]
    current: seq[string]      ## for each of `old`: the digest of the new version
    notes: seq[string]
    imports: seq[(uint64, string, uint64)]
  Session = object
    mainNif, exe, state, patch, request, response, build: string
    old: seq[OldCode]
    current: Table[string, string]   ## proc -> digest of its newest version

proc session(mainNif, build: string): Session =
  let base = mainNif.changeFileExt("").changeFileExt("")
  Session(mainNif: mainNif, exe: base & ".live", state: base & ".live.state",
          patch: base & ".live.patch", request: base & ".live.request",
          response: base & ".live.response", build: build)

proc nifasm(): string = getAppDir() / "nifasm"

proc respond(s: Session; answer: string) =
  writeFile s.response & ".tmp", answer
  removeFile s.request
  moveFile s.response & ".tmp", s.response

proc ended(s: Session; code: int) {.noreturn.} =
  if fileExists(s.request): respond s, "1\nthe program ended\n"
  quit code

proc stillRunning(c: Child; s: Session): seq[string] =
  ## The procs a stopped thread executes in a version that differs from the
  ## newest one. A new version is reached by CALLING it, so a loop that never
  ## returns goes on as it was; the user has to hear about that instead of a
  ## plain "applied". Every word of a stack that points into old code counts as a
  ## return address: a stale one can cause a needless note, never hide a needed
  ## one.
  result = @[]
  let words = codeAddresses(c)
  for o in s.old:
    if o.digest != s.current[o.name] and o.name notin result:
      for w in words:
        if w >= o.start and w < o.stop:
          result.add o.name
          break

proc readPatch(s: Session): Patch =
  ## Done while the program still runs: the text of a large one takes a while.
  result = Patch()
  for line in lines(s.patch):
    let f = line.split('\t')
    case f[0]
    of "w":
      var data = newSeq[byte](f[2].len div 2)
      for i in 0 ..< data.len: data[i] = byte(parseHexInt(f[2][2*i .. 2*i+1]))
      result.writes.add (uint64(parseBiggestUInt(f[1])), data)
    of "j": result.jumps.add (uint64(parseBiggestUInt(f[1])), uint64(parseBiggestUInt(f[2])))
    of "v":
      let start = uint64(parseBiggestUInt(f[1]))
      result.old.add OldCode(start: start, stop: start + uint64(parseInt(f[2])), digest: f[3], name: f[5])
      result.current.add f[4]
    of "x":
      result.imports.add (uint64(parseBiggestUInt(f[1])), f[2], uint64(parseBiggestUInt(f[3])))
    of "n": result.notes.add f[1]
    else: die s.patch & ": malformed patch: " & line

proc apply(c: Child; s: var Session; p: Patch): tuple[changed, waiting: seq[string]] =
  ## The child is stopped. All new code and data first, the jumps to it last.
  result = (@[], @[])
  for (vaddr, data) in p.writes: writeMem c, vaddr, data
  for i, o in p.old:
    s.old.add o
    s.current[o.name] = p.current[i]
    if o.digest != p.current[i]: result.changed.add o.name
  redirect c, p.jumps
  result.waiting = stillRunning(c, s)

proc ms(a, b: MonoTime): string = formatFloat((b - a).inMicroseconds.float / 1000, ffDecimal, 1) & " ms"

proc handle(c: var Child; s: var Session): string =
  ## One reload, as the text of its response; the first line is the exit code.
  let t0 = getMonoTime()
  if s.build.len > 0:
    let (o, code) = exec(c, s.build, s.response & ".log")
    if c.ended: return ""
    if code != 0: return "1\nthe build failed, the program runs on unchanged\n" & o
  let t1 = getMonoTime()
  let (o, code) = exec(c, quoteShellCommand([nifasm(), "--live-state:" & s.state, "--live-patch",
                                             "-o:" & s.patch, s.mainNif]), s.response & ".log")
  if c.ended: return ""
  if code == 3: return "3\n" & o
  if code != 0: return "1\nnifasm failed, the program runs on unchanged\n" & o
  let patch = readPatch(s)
  let t2 = getMonoTime()
  stopAll c
  if c.ended: return ""
  for (slot, name, known) in patch.imports:
    if not bindImport(c, slot, name, known):
      resumeAll c
      return "3\nrefused: cannot find the external proc `" & name & "`\n"
  let r = apply(c, s, patch)
  moveFile s.state & ".new", s.state
  resumeAll c
  let t3 = getMonoTime()
  result = "0\napplied in " & ms(t0, t3) & " (build " & ms(t0, t1) &
           ", link " & ms(t1, t2) & ", program stopped " & ms(t2, t3) & ")\n"
  if r.changed.len == 0: result.add "no code changed\n"
  for n in r.changed: result.add "changed: " & n & "\n"
  for n in r.waiting:
    result.add "NOT in effect yet: `" & n & "` is still executing its old code; the new version " &
               "runs when it is called again\n"
  for n in patch.notes: result.add "note: " & n & "\n"

proc run(s: var Session; args: seq[string]) =
  let link = quoteShellCommand([nifasm(), "--live-state:" & s.state, "-o:" & s.exe, s.mainNif])
  if execCmd(link) != 0: die "failed: " & link
  removeFile s.request
  removeFile s.response
  var c = start(s.exe, args)
  while not c.ended:
    if serve(c): discard
    elif fileExists(s.request):
      let answer = handle(c, s)
      if not c.ended: respond s, answer
    else: sleep 2
  ended s, c.exitCode

proc reload(s: Session) =
  if not fileExists(s.state): die "not running: " & s.mainNif
  removeFile s.response
  writeFile s.request, ""
  let start = getMonoTime()
  while not fileExists(s.response):
    if (getMonoTime() - start).inSeconds > 120: die "no answer; is `nifexec run` still running?"
    sleep 2
  let answer = readFile(s.response)
  let nl = answer.find('\n')
  stdout.write answer.substr(nl + 1)
  quit parseInt(answer.substr(0, nl - 1))

proc main() =
  var cmd, mainNif, build = ""
  var args: seq[string] = @[]
  var rest = false
  for p in commandLineParams():
    if rest: args.add p
    elif p == "--": rest = true
    elif p.startsWith("--build:"): build = p.substr(len("--build:"))
    elif p.startsWith("-"): die "unknown option: " & p
    elif cmd.len == 0: cmd = p
    elif mainNif.len == 0: mainNif = p
    else: die "unexpected argument: " & p
  if mainNif.len == 0 or cmd notin ["run", "reload"]:
    quit "usage: nifexec run [--build:CMD] main.asm.nif [-- args] | nifexec reload main.asm.nif"
  var s = session(absolutePath(mainNif), build)
  if cmd == "run": run(s, args) else: reload(s)

main()
