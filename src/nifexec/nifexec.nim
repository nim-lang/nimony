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

import std / [tables, os, osproc, posix, strutils, monotimes, times, syncio, dynlib]
import moves, repl, interrupt
import "../nifasm/image" / framewalk
when defined(linux) and defined(amd64): import child_linux
elif defined(macosx) and defined(arm64): import child_macos
else: {.error: "nifexec is implemented for Linux x86-64 and macOS arm64 only".}

type
  Patch = object
    ## What `nifasm --live-patch` wrote, see `image/writelive`.
    writes: seq[(uint64, seq[byte])]
    jumps: seq[(uint64, uint64)]
    loops: seq[Loop]
    old: seq[OldCode]
    current: seq[string]      ## for each of `old`: the digest of the new version, if any
    moves: seq[Move]
    types: seq[string]        ## that have another layout
    dataEnd: uint64           ## of the globals before this patch
    notes: seq[string]
    imports: seq[(uint64, string, uint64)]
    libs: seq[seq[string]]    ## the names of a library to try, then a proc in it
  Loop = object
    ## Who comes to the start of this one goes on with the one that is entered at `next`.
    ## `enter`: where this one is entered.
    enter, start, stop, next: uint64
    generation: int           ## of the version that `next` belongs to
  Session = object
    mainNif, exe, state, patch, request, response, build: string
    old: seq[OldCode]
    loops: seq[Loop]
    known: Table[uint64, int]        ## start of an old proc -> index in `old`
    current: Table[string, string]   ## proc -> digest of its newest version
    generation: int
    frames: FrameTable               ## all the procs the program has had
    files: Table[string, string]     ## a library -> what tells its file from another one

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

proc ended(s: Session; code: int) =
  ## Ends with the exit code of the program, which `quit` would not let exceed 127.
  if fileExists(s.request): respond s, "1\nthe program ended\n"
  exitnow cint(code)

proc wordsInUse(c: Child; s: Session): seq[uint64] =
  ## Of the stacks of all threads.
  result = @[]
  for stack in stacks(c): result.add wordsInUse(s.frames, stack)

proc leaves(s: Session; address: uint64): bool =
  ## Whether the code at `address` is in a loop whose next round is in the newest version.
  ## From each version one gets to the next one only.
  result = false
  for l in s.loops:
    if address >= l.enter and address < l.stop:
      if l.generation == s.generation or leaves(s, l.next): return true

proc stillRunning(c: Child; s: Session): tuple[waiting, soon: seq[string]] =
  ## The procs a stopped thread executes in a version that differs from the
  ## newest one. A new version is reached by CALLING it, so a loop that never
  ## returns goes on as it was; the user has to hear about that instead of a
  ## plain "applied". Every word in use that points into old code counts as a
  ## return address: a stale one can cause a needless note, never hide a needed
  ## one. The start of a proc is something else: its value, or a suspended call on
  ## its way through the scheduler, and nifasm has a note about those.
  ## `soon`: in a loop that goes on with the new version when it comes to its start.
  result = (@[], @[])
  let words = wordsInUse(c, s)
  for o in s.old:
    if o.digest != s.current.getOrDefault(o.name, o.digest) and shown(o) notin result.waiting:
      for w in words:
        if w > o.start and w < o.stop:
          if leaves(s, w):
            if shown(o) notin result.soon: result.soon.add shown(o)
          else:
            result.waiting.add shown(o)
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
    of "o":
      let start = uint64(parseBiggestUInt(f[1]))
      result.loops.add Loop(enter: start - uint64(parseInt(f[3])), start: start,
                            stop: start + uint64(parseInt(f[2])),
                            next: uint64(parseBiggestUInt(f[4])), generation: s.generation + 1)
    of "v":
      let start = uint64(parseBiggestUInt(f[1]))
      result.old.add OldCode(start: start, stop: start + uint64(parseInt(f[2])), digest: f[3],
                             name: f[5], uses: f[6], passive: f[7], frame: f[8],
                             generation: s.generation)
      result.current.add f[4]
    of "m":
      var m = Move(old: uint64(parseBiggestUInt(f[1])), size: parseInt(f[2]),
                   new: uint64(parseBiggestUInt(f[3])), name: f[5])
      for part in f[4].split(','):
        let p = part.split(':')
        m.parts.add (parseInt(p[0]), parseInt(p[1]), parseInt(p[2]))
      result.moves.add m
    of "c": result.types.add f[1]
    of "d": result.dataEnd = uint64(parseBiggestUInt(f[1]))
    of "x":
      result.imports.add (uint64(parseBiggestUInt(f[1])), f[2], uint64(parseBiggestUInt(f[3])))
    of "l": result.libs.add f[1 .. ^1]
    of "n": result.notes.add f[1]
    else: die s.patch & ": malformed patch: " & line
  var index = initTable[uint64, int]()
  for i, o in result.old: index[o.start] = i
  for (old, new) in result.jumps: result.old[index[old]].next = new

proc obstacle(c: Child; s: Session; k: var Checker; dataEnd: uint64): tuple[why: string, lasting: bool] =
  ## Why the globals cannot move now, "" if they can. The child is stopped.
  ## `lasting`: it is not a proc that will have returned a moment later.
  result = (onStack(k, registers(c) & wordsInUse(c, s)), false)
  if result.why.len == 0:
    for words in writableMemory(c, dataEnd):
      result.why = if words.len > 0: inMemory(k, words) else: "not all of its memory can be read"
      if result.why.len > 0:
        result.lasting = true
        return

proc stopForMoves(c: var Child; s: Session; p: Patch; paused: var Duration): string =
  ## Stop the child where the globals can move. What is in the way is mostly a
  ## proc that will have returned a moment later. `paused` is how long all the
  ## attempts together held it. Of the reasons a lasting one is told, else the one that
  ## was in the way most often: at the last attempt it can be a proc that runs for a moment.
  result = ""
  var code = p.old
  for o in s.old:
    # One that the program no longer had is in the patch, too.
    var again = false
    if o.next == 0:
      for i in 0 ..< p.old.len:
        if p.old[i].start == o.start:
          code[i].generation = o.generation
          again = true
    if not again: code.add o
  var k = initChecker(code, p.moves, p.types)
  let start = getMonoTime()
  var tries = 0
  var lasting = ""
  var reasons = initCountTable[string]()
  while true:
    let stopped = getMonoTime()
    stopAll c
    if c.ended: return
    let o = obstacle(c, s, k, p.dataEnd)
    if o.why.len == 0:
      paused = paused + (getMonoTime() - stopped)
      return ""
    if o.lasting: lasting = o.why
    reasons.inc o.why
    result = if lasting.len > 0: lasting else: reasons.largest.key
    resumeAll c
    paused = paused + (getMonoTime() - stopped)
    if (getMonoTime() - start).inMilliseconds > 2000: return
    inc tries
    let next = getMonoTime() + initDuration(milliseconds = 1 + tries mod 13)
    while getMonoTime() < next and not c.ended:
      if not serve(c): sleep 1
    if c.ended: return

proc moveGlobals(c: Child; p: Patch) =
  for m in p.moves:
    var was = newSeq[byte](m.size)
    readMem c, m.old, was
    for (src, dest, size) in m.parts:
      writeMem c, m.new + uint64(dest), was.toOpenArray(src, src + size - 1)

proc apply(c: Child; s: var Session; p: Patch): tuple[changed, waiting, soon: seq[string]] =
  ## The child is stopped. All new code and data first, the jumps to it last.
  result = (@[], @[], @[])
  for (vaddr, data) in p.writes: writeMem c, vaddr, data
  moveGlobals c, p
  for i, o in p.old:
    if s.known.hasKey(o.start): s.old[s.known[o.start]].next = o.next
    else:
      s.known[o.start] = s.old.len
      s.old.add o
    if p.current[i].len == 0: continue             # the program has no such proc now
    s.current[o.name] = p.current[i]
    if o.digest != p.current[i] and shown(o) notin result.changed: result.changed.add shown(o)
  inc s.generation
  var jumps = p.jumps
  for l in p.loops: jumps.add (l.start, l.next)
  redirect c, jumps
  s.loops.add p.loops
  (result.waiting, result.soon) = stillRunning(c, s)

proc ms(d: Duration): string = formatFloat(d.inMicroseconds.float / 1000, ffDecimal, 1) & " ms"

proc ms(a, b: MonoTime): string = ms(b - a)

proc exec(c: var Child; cmd, log: string): (string, int) =
  ## Run a shell command, with its output in `log`, while the program keeps running.
  ## If that ends first the rest is of no interest, and there may be no log yet.
  let p = startProcess("/bin/sh", args = ["-c", "exec >" & quoteShell(log) & " 2>&1\n" & cmd],
                       options = {poParentStreams})
  c.helper = Pid(p.processID)
  while c.helper != 0 and not c.ended:
    if not serve(c): sleep 1
  if c.ended: return ("", 1)
  result = (readFile(log), c.helperExit)
  removeFile log

proc inImage(path, exe: string): string =
  ## A path that the loader takes relative to the program.
  result = path
  for name in ["@executable_path", "@loader_path", "$ORIGIN"]:
    if path.startsWith(name): return exe.parentDir & path.substr(name.len)

proc probe(exe: string; wanted: seq[string]) =
  ## `nifexec probe EXE library… proc -- library… proc --`, a process of its own: loading a
  ## library runs code in it. The program would do the same in the middle of a call, and
  ## end if it fails.
  var missing = false
  var names: seq[string] = @[]
  for w in wanted:
    if w != "--":
      names.add w
      continue
    let symbol = names.pop
    var lib: LibHandle = nil
    var found = ""
    for n in names:
      if lib == nil:
        lib = loadLib(inImage(n, exe))
        found = n
    if lib == nil:
      missing = true
      echo "refused: cannot load the library `", names.join("` or `"), "` for the proc `", symbol, "`"
    elif symAddr(lib, cstring(symbol)) == nil:
      missing = true
      echo "refused: the library `", found, "` has no proc `", symbol, "`"
    names.setLen 0
  quit(if missing: 3 else: 0)

proc replacedLibs(c: Child; s: var Session): seq[string] =
  ## The loader gives the program the library it has when the path is the same, whatever
  ## is in the file now. Libraries met for the first time are only taken note of.
  result = @[]
  var dir = ""
  for line in lines(s.state):
    if not line.startsWith("b\t"): continue
    if dir.len == 0: dir = workDir(c)
    if dir.len == 0: return                     # the program is about to end
    let names = line.split('\t')
    for i in 2 ..< names.len - 1:
      let path = dir / inImage(names[i], s.exe)
      if '/' in names[i] and fileExists(path):
        let info = getFileInfo(path)
        let file = $info.id & " " & $info.size & " " & $info.lastWriteTime.toUnix & " " & $info.lastWriteTime.nanosecond
        if not s.files.hasKey(path): s.files[path] = file
        elif s.files[path] != file and names[i] notin result: result.add names[i]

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
  if patch.libs.len > 0:
    let dir = workDir(c)
    if dir.len == 0: return "1\nthe program is about to end\n"
    var cmd = @[getAppFilename(), "probe", s.exe]
    for names in patch.libs: cmd.add names & "--"
    let (o, code) = exec(c, "cd " & quoteShell(dir) & " && " & quoteShellCommand(cmd), s.response & ".log")
    if c.ended: return ""
    if code == 3: return "3\n" & o
    if code != 0: return "3\nrefused: loading the libraries that the new version needs fails\n" & o
  for o in patch.old: s.frames.add o.start, int(o.stop - o.start), o.frame
  s.frames.finish
  let t2 = getMonoTime()
  var paused = initDuration()
  if patch.moves.len > 0 or patch.types.len > 0:
    let why = stopForMoves(c, s, patch, paused)
    if c.ended: return ""
    if why.len > 0:
      var names: seq[string] = @[]
      for m in patch.moves: names.add "global variable `" & m.name & "`"
      if names.len == 0:
        for t in patch.types: names.add "type `" & t & "`"
      return "3\nrefused: no moment was found to change the layout of " & names.join(", ") & ": " & why & "\n"
  let t3 = getMonoTime()
  if patch.moves.len == 0 and patch.types.len == 0:
    stopAll c
    if c.ended: return ""
  for (slot, name, known) in patch.imports:
    if not bindImport(c, slot, name, known):
      resumeAll c
      return "3\nrefused: cannot find the external proc `" & name & "`\n"
  let r = apply(c, s, patch)
  let replaced = replacedLibs(c, s)
  moveFile s.state & ".new", s.state
  discard replacedLibs(c, s)                    # the new ones
  resumeAll c
  let t4 = getMonoTime()
  paused = paused + (t4 - t3)
  result = "0\napplied in " & ms(t0, t4) & " (build " & ms(t0, t1) &
           ", link " & ms(t1, t2) & ", program stopped " & ms(paused) & ")\n"
  if r.changed.len == 0: result.add "no code changed\n"
  for n in r.changed: result.add "changed: " & n & "\n"
  for n in r.waiting:
    result.add "NOT in effect yet: `" & n & "` is still executing its old code; the new version " &
               "runs when it is called again\n"
  for n in r.soon:
    if n notin r.waiting:
      result.add "soon in effect: `" & n & "` goes on in its new version with the next round of its loop\n"
  for n in patch.notes: result.add "note: " & n & "\n"
  for n in replaced:
    result.add "note: the file of the library `" & n & "` is another one now, and the program keeps " &
               "the one it loaded; a library with another name is loaded\n"

var interrupts = 0            ## how many are to be dealt with

proc onInterrupt(sig: cint) {.noconv.} = inc interrupts

proc run(s: var Session; args: seq[string]; isRepl: bool) =
  let link = quoteShellCommand([nifasm(), "--live-state:" & s.state, "-o:" & s.exe, s.mainNif])
  if execCmd(link) != 0: die "failed: " & link
  removeFile s.request
  var c = start(s.exe, args, ignoreInterrupt = isRepl)
  if isRepl: signal(SIGINT, onInterrupt)
  discard replacedLibs(c, s)
  var isStuck = false
  while not c.ended:
    if serve(c): discard
    elif interrupts > 0:
      interrupts = 0
      if isStuck: kill c
      elif not interrupt(c, s.state, s.mainNif, s.old):
        isStuck = true
        echo "no safe place was found to stop it; another Ctrl-C ends the program"
        flushFile stdout
    elif fileExists(s.request):
      let answer = handle(c, s)
      isStuck = false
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
  var rest, isRepl = false
  for p in commandLineParams():
    if rest: args.add p
    elif p == "--": rest = true
    elif p.startsWith("--build:"): build = p.substr(len("--build:"))
    elif p == "--repl": isRepl = true               # started by it, see `interrupt`
    elif p.startsWith("-"): die "unknown option: " & p
    elif cmd.len == 0:
      cmd = p
      rest = cmd == "probe"
    elif mainNif.len == 0: mainNif = p
    else: die "unexpected argument: " & p
  if cmd == "probe" and args.len > 0: probe args[0], args[1 .. ^1]
  if cmd == "repl" and mainNif.len == 0:
    repl.repl()
    return
  if mainNif.len == 0 or cmd notin ["run", "reload"]:
    quit "usage: nifexec run [--build:CMD] main.asm.nif [-- args] | nifexec reload main.asm.nif | nifexec repl"
  var s = session(absolutePath(mainNif), build)
  if cmd == "run": run(s, args, isRepl) else: reload(s)

main()
