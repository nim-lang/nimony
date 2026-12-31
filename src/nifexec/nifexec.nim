#
#           nifexec — the "execute" step of the native backend
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#

## Runs a natively compiled program and replaces its code while it runs.
##
##   nifexec run [--build:CMD] main.asm.nif [-- program arguments]
##   nifexec reload [--at-call] main.asm.nif
##
## `run` links the program with nifasm's `--live-state`, starts it as a traced
## child and waits. `reload`, from another terminal (or an agent), makes it run
## CMD — the `nimony n` that brings the `.asm.nif` files up to date — then
## `nifasm --live-patch`, and write the result into the child. `reload` prints
## what happened and exits with 0 (applied), 3 (refused: the program runs on,
## unchanged) or 1 (the build failed: ditto). With `--at-call` the new version is
## applied only while the program waits in `maybeHotCodeReload`.
##
## The program itself is not involved: no agent thread, no table of pointers, no
## writable code page. It is stopped while it is written to. All a proc contributes
## is the nop it starts with. How to do that is up to `child_linux` and
## `child_macos`.

when defined(nimony):
  {.feature: "lenientnils".}

import std / [tables, os, osproc, posix, strutils, monotimes, times, syncio, dynlib, files]
import moves, hostcalls
import "../nifasm/image" / framewalk
import "../nifasm/core" / livestate
import "../lib" / [nifcore, nifcoreparse]
when defined(linux) and defined(amd64): import child_linux
elif defined(macosx) and defined(arm64): import child_macos
else: {.error: "nifexec is implemented for Linux x86-64 and macOS arm64 only".}

include ".." / lib / compat2          # onRaiseQuit, path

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
    classes: seq[string]      ## whose objects call other methods now
    dataEnd: uint64           ## of the globals before this patch
    notes: seq[string]
    imports: seq[(uint64, string, uint64)]
    libs: seq[seq[string]]    ## the names of a library to try, then a proc in it
  Session = object
    mainNif, exe, state, patch, request, response, build: string
    old: seq[OldCode]
    loops: seq[Loop]
    known: Table[uint64, int]        ## start of an old proc -> index in `old`
    current: Table[string, string]   ## proc -> digest of its newest version
    generation: int
    frames: FrameTable               ## all the procs the program has had
    libs: seq[string]                ## those the newest version loads itself
    reloadState: uint64              ## address of the `nimReloadState` of `std/livereload`, or 0
    files: Table[string, string]     ## a library -> what tells its file from another one

const
  Patience = 2000           ## milliseconds to wait for the program to be where it can change

proc session(mainNif, build: string): Session =
  let base = mainNif.changeFileExt("").changeFileExt("")
  Session(mainNif: mainNif, exe: base & ".live", state: base & ".live.state",
          patch: base & ".live.patch", request: base & ".live.request",
          response: base & ".live.response", build: build)

proc nifasm(): string = getAppDir() / "nifasm"

proc remove(file: string) = onRaiseQuit removeFile(path(file))

proc move(source, dest: string) = onRaiseQuit moveFile(path(source), path(dest))

proc respond(s: Session; answer: string) =
  onRaiseQuit writeFile(s.response & ".tmp", answer)
  remove s.request
  move s.response & ".tmp", s.response

proc attend(s: Session) =
  ## Holds a lock on the executable until this process ends. The kernel takes it back then,
  ## whatever the reason for the end is. Where the file system has no locks, `isAttended`
  ## fails to get one, too, and only the time limit of `reload` is left.
  var exe = s.exe
  let fd = cint(pcall open(exe.toCString, O_RDONLY or O_CLOEXEC))
  if fd < 0: die "cannot open " & s.exe & ": " & errorText(clong(fd))
  discard pcall flock(fd, LOCK_SH)

proc isAttended(s: Session): bool =
  ## Whether there is a `nifexec run` for it. A process that has ended and that nobody
  ## has waited for still has its number, but no lock.
  var exe = s.exe
  let fd = cint(pcall open(exe.toCString, O_RDONLY or O_CLOEXEC))
  if fd < 0: return false
  result = pcall(flock(fd, LOCK_EX or LOCK_NB)) < 0
  discard close(fd)

proc ended(s: Session; code: int) =
  ## Ends with the exit code of the program, which `quit` would not let exceed 127.
  if fileExists(s.request): respond s, "1\nthe program ended\n"
  exitnow cint(code)

proc wordsInUse(c: Child; s: Session): seq[uint64] =
  ## Of the stacks of all threads.
  result = @[]
  for stack in stacks(c):
    for w in wordsInUse(s.frames, stack): result.add w

proc leaves(s: Session; address: uint64): bool =
  ## Whether the code at `address` is in a loop whose next round is in the newest version.
  ## From each version one gets to the next one only.
  result = false
  for l in s.loops:
    if address >= l.enter and address < l.stop:
      if l.generation == s.generation or leaves(s, l.next): return true

proc comesToLoop(s: Session; o: OldCode; address: uint64): bool =
  ## Whether `o`, which goes on from `address`, can get to a loop that leaves for the newest version.
  result = false
  let first = o.start + uint64(earliest(o, int(address - o.start)))
  for l in s.loops:
    if l.start >= o.start and l.stop <= o.stop and l.stop > first and leaves(s, l.start): return true

proc stillRunning(c: Child; s: Session): tuple[waiting, ahead, soon: seq[string], stay: seq[(int, int)]] =
  ## The procs a stopped thread executes in a version that differs from the
  ## newest one. A new version is reached by CALLING it, so a loop that never
  ## returns goes on as it was; the user has to hear about that instead of a
  ## plain "applied". Every word in use that points into old code counts as a
  ## return address: a stale one can cause a needless note, never hide a needed
  ## one. The start of a proc is something else: its value, or a suspended call on
  ## its way through the scheduler, and nifasm has a note about those.
  ## `soon`: in a loop that goes on with the new version when it comes to its start.
  ## `ahead`: not in such a loop, but it can still come to one.
  ## `stay`: where those of `waiting` and `ahead` are, see `callsNew`.
  result = (@[], @[], @[], @[])
  let words = wordsInUse(c, s)
  for i, o in s.old:
    if o.digest != s.current.getOrDefault(o.name, o.digest):
      for w in words:
        if w > o.start and w < o.stop:
          if leaves(s, w):
            if shown(o) notin result.soon: result.soon.add shown(o)
          else:
            result.stay.add (i, int(w - o.start))
            if comesToLoop(s, o, w):
              if shown(o) notin result.ahead: result.ahead.add shown(o)
            elif shown(o) notin result.waiting: result.waiting.add shown(o)

proc callsNew(s: Session; stay: seq[(int, int)]): seq[(string, string)] =
  ## The old procs that go on from `stay`, each with a proc it can still call and gets in
  ## another version than the one it was compiled with. Nothing has checked these two together.
  result = @[]
  if stay.len == 0: return
  var index = initTable[(int, string), int]()
  for i, o in s.old: index[(o.generation, o.name)] = i
  for (i, at) in stay:
    let user = s.old[i]
    let start = earliest(user, at)
    for (stop, name) in user.uses.names:
      if stop <= start: continue
      var callee = index.getOrDefault((user.generation, name), -1)
      if callee < 0: continue                      # not a proc
      let was = s.old[callee]
      # As in `moves.sees`: a call lands in new code, unless there is none that could take it.
      while callee >= 0 and s.old[callee].next != 0:
        callee = s.known.getOrDefault(s.old[callee].next, -1)
      let now = if callee < 0: s.current.getOrDefault(name, was.digest) else: s.old[callee].digest
      if now != was.digest and (shown(user), shown(was)) notin result:
        result.add (shown(user), shown(was))

proc readPatch(s: Session): Patch =
  ## Done while the program still runs: the text of a large one takes a while.
  result = Patch()
  var b = parseFromFile(s.patch)
  var n = beginRead(b)
  if not n.hasMore or not isNode(n, "stmts"): die s.patch & ": malformed patch"
  n.loopInto:
    if n.kind != TagLit: malformed()
    var c = sub(n)
    case n.tags.tagName(n.cursorTagId)
    of "write":
      let vaddr = uint64(takeInt(c))
      let bytes = takeText(c)
      var data = newSeq[byte](bytes.len)
      for i in 0 ..< data.len: data[i] = byte(bytes[i])
      result.writes.add (vaddr, data)
    of "jump":
      let old = uint64(takeInt(c))
      result.jumps.add (old, uint64(takeInt(c)))
    of "loop":
      let start = takeInt(c)
      let size = takeInt(c)
      let room = takeInt(c)
      result.loops.add Loop(enter: uint64(start - room), start: uint64(start),
                            stop: uint64(start + size), next: uint64(takeInt(c)),
                            generation: s.generation + 1)
    of "version":
      let start = takeInt(c)
      var o = OldCode(start: uint64(start), stop: uint64(start + takeInt(c)),
                      generation: s.generation)
      o.digest = takeText(c)
      result.current.add takeText(c)
      o.name = takeText(c)
      o.uses = takeUses(c)
      o.passive = takeText(c)
      o.frame = takeFrame(c)
      result.old.add o
    of "move":
      var m = Move(old: uint64(takeInt(c)))
      m.size = takeInt(c)
      m.new = uint64(takeInt(c))
      m.name = takeText(c)
      while c.hasMore:
        if not isNode(c, "part"): malformed()
        var p = sub(c)
        let src = takeInt(p)
        let dest = takeInt(p)
        m.parts.add (src, dest, takeInt(p))
        skip c
      result.moves.add m
    of "changed": result.types.add takeText(c)
    of "class": result.classes.add takeText(c)
    of "dataend": result.dataEnd = uint64(takeInt(c))
    of "import":
      let vaddr = uint64(takeInt(c))
      let name = takeText(c)
      result.imports.add (vaddr, name, uint64(takeInt(c)))
    of "library": result.libs.add takeTexts(c)
    of "note": result.notes.add takeText(c)
    else: malformed()
    skip n
  var index = initTable[uint64, int]()
  for i, o in result.old: index[o.start] = i
  for (old, new) in result.jumps: result.old[index.getOrQuit(old)].next = new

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

proc stopForMoves(c: var Child; s: Session; p: Patch; paused: var int64): string =
  ## Stop the child where the globals can move. What is in the way is mostly a
  ## proc that will have returned a moment later. `paused` is how long all the
  ## attempts together held it, in nanoseconds. Of the reasons a lasting one is told, else the one that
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
  var k = initChecker(code, p.moves, p.types, s.loops & p.loops)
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
      paused += (getMonoTime() - stopped).inNanoseconds
      return ""
    if o.lasting: lasting = o.why
    reasons.inc o.why
    result = if lasting.len > 0: lasting else: reasons.largest.key
    resumeAll c
    paused += (getMonoTime() - stopped).inNanoseconds
    if (getMonoTime() - start).inMilliseconds > Patience: return
    inc tries
    let next = getMonoTime() + initDuration(milliseconds = 1 + tries mod 13)
    while getMonoTime() < next and not c.ended:
      if not serve(c): sleep 1
    if c.ended: return

proc writeReloadState(c: Child; s: Session; value: byte) =
  # Both systems are little-endian, and the values are small.
  if s.reloadState != 0: writeMem c, s.reloadState, [value]

proc awaitCall(c: var Child; s: Session): bool =
  ## Have the program wait in `maybeHotCodeReload`, see `std/livereload`. False if it does
  ## not come there.
  result = false
  stopAll c
  if c.ended: return
  writeReloadState c, s, 1
  resumeAll c
  let start = getMonoTime()
  while not result and (getMonoTime() - start).inMilliseconds <= Patience:
    if not serve(c): sleep 1
    # Only a program that is stopped cannot end while its memory is read.
    if not c.ended: stopAll c
    if c.ended: return
    var state = [0'u8]
    readMem c, s.reloadState, state
    result = state[0] == 2
    resumeAll c

proc release(c: var Child; s: Session) =
  ## The opposite of `awaitCall`.
  if s.reloadState != 0:
    stopAll c
    if c.ended: return
    writeReloadState c, s, 0
    resumeAll c

proc moveGlobals(c: Child; p: Patch) =
  for m in p.moves:
    var was = newSeq[byte](m.size)
    readMem c, m.old, was
    for (src, dest, size) in m.parts:
      writeMem c, m.new + uint64(dest), was.toOpenArray(src, src + size - 1)

proc apply(c: Child; s: var Session; p: Patch): tuple[changed, waiting, ahead, soon: seq[string], stay: seq[(int, int)]] =
  ## The child is stopped. All new code and data first, the jumps to it last.
  result = (@[], @[], @[], @[], @[])
  for (vaddr, data) in p.writes: writeMem c, vaddr, data
  moveGlobals c, p
  for i, o in p.old:
    if s.known.hasKey(o.start): s.old[s.known.getOrQuit(o.start)].next = o.next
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
  for l in p.loops: s.loops.add l
  (result.waiting, result.ahead, result.soon, result.stay) = stillRunning(c, s)

proc ms(d: Duration): string = formatFloat(d.inMicroseconds.float / 1000, ffDecimal, 1) & " ms"

proc ms(a, b: MonoTime): string = ms(b - a)

proc exec(c: var Child; cmd, log: string): (string, int) =
  ## Run a shell command, with its output in `log`, while the program keeps running.
  ## If that ends first the rest is of no interest, and there may be no log yet.
  ## A command that cannot be run is one that fails: `nifexec` must not end, as the
  ## program would end with it.
  var p: Process = nil
  try:
    p = startProcess("/bin/sh", args = ["-c", "exec >" & quoteShell(log) & " 2>&1\n" & cmd],
                     options = {poParentStreams})
  except:
    let why = when defined(nimony): "" else: ": " & getCurrentExceptionMsg()
    return ("cannot start `/bin/sh`" & why & "\n", 1)
  c.helper = Pid(p.processID)
  while c.helper != 0 and not c.ended:
    if not serve(c): sleep 1
  if c.ended: return ("", 1)
  try:
    result = (readFile(log), c.helperExit)
  except:
    return ("the command cannot write its output to `" & log & "`\n", 1)
  remove log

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
    var symbol = names.pop
    var lib = LibHandle(nil)
    var found = ""
    for n in names:
      if lib == nil:
        lib = loadLib(inImage(n, exe))
        found = n
    if lib == nil:
      missing = true
      echo "refused: cannot load the library `", names.join("` or `"), "` for the proc `", symbol, "`"
    elif symAddr(lib, symbol.toCString) == nil:
      missing = true
      echo "refused: the library `", found, "` has no proc `", symbol, "`"
    names.setLen 0
  quit(if missing: 3 else: 0)

proc readRecord(state: string): tuple[libs: seq[string], reloadState: uint64] =
  ## `libs`: every name the program may load a library by.
  result = (@[], 0'u64)
  let record = load(state)
  for _, names in record.libs:
    for i in 0 ..< names.len - 1:
      if names[i] notin result.libs: result.libs.add names[i]
  for name, v in record.gvars:
    if name.startsWith("nimReloadState.0."): result.reloadState = record.bssVaddr + uint64(v.off)

proc replacedLibs(c: Child; s: var Session): seq[string] =
  ## The loader gives the program the library it has when the path is the same, whatever
  ## is in the file now. Libraries met for the first time are only taken note of.
  result = @[]
  if s.libs.len == 0: return
  let dir = workDir(c)
  if dir.len == 0: return                       # the program is about to end
  for name in s.libs:
    var path = inImage(name, s.exe)
    if not path.isAbsolute: path = dir / path
    var info {.noinit.}: Stat
    if '/' in name and stat(path.toCString, info) == 0:
      let file = $info.st_dev & " " & $info.st_ino & " " & $info.st_size & " " &
                 $int64(info.st_mtim.tv_sec) & " " & $info.st_mtim.tv_nsec
      let known = s.files.getOrDefault(path)
      if known.len == 0: s.files[path] = file
      elif known != file: result.add name

proc handle(c: var Child; s: var Session): string =
  ## One reload, as the text of its response; the first line is the exit code.
  let t0 = getMonoTime()
  let atCall = onRaiseQuit(readFile(s.request)) == "at-call"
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
  let (libs, reloadState) = readRecord(s.state & ".new")
  if patch.libs.len > 0:
    let dir = workDir(c)
    if dir.len == 0: return "1\nthe program is about to end\n"
    var cmd = @[getAppFilename(), "probe", s.exe]
    for names in patch.libs:
      for n in names: cmd.add n
      cmd.add "--"
    let (o, code) = exec(c, "cd " & quoteShell(dir) & " && " & quoteShellCommand(cmd), s.response & ".log")
    if c.ended: return ""
    if code == 3: return "3\n" & o
    if code != 0: return "3\nrefused: loading the libraries that the new version needs fails\n" & o
  for o in patch.old: s.frames.add o.start, int(o.stop - o.start), o.frame
  s.frames.finish
  let t2 = getMonoTime()
  let waits = s.reloadState != 0 and awaitCall(c, s)
  if c.ended: return ""
  if atCall and not waits:
    let why =
      if s.reloadState == 0: "it does not import `std/livereload`"
      else: "it did not call `maybeHotCodeReload` within " & $(Patience div 1000) & " s"
    return "3\nrefused: the program is not at a call, " & why & "\n"
  let called = getMonoTime()
  var paused = 0'i64                            # nanoseconds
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
  move s.state & ".new", s.state
  s.libs = libs
  let asked = s.reloadState != 0
  s.reloadState = reloadState
  discard replacedLibs(c, s)                    # the new ones
  resumeAll c
  let t4 = getMonoTime()
  if waits: paused = (t4 - called).inNanoseconds
  else: paused += (t4 - t3).inNanoseconds
  result = "0\napplied in " & ms(t0, t4) & " (build " & ms(t0, t1) &
           ", link " & ms(t1, t2) & ", program stopped " & ms(initDuration(nanoseconds = paused)) & ")\n"
  if r.changed.len == 0 and patch.classes.len == 0: result.add "no code changed\n"
  for n in r.changed: result.add "changed: " & n & "\n"
  for n in patch.classes: result.add "changed: the methods of class `" & n & "`\n"
  for n in r.waiting:
    result.add "NOT in effect yet: `" & n & "` is still executing its old code; the new version " &
               "runs when it is called again\n"
  for n in r.ahead:
    if n notin r.waiting:
      result.add "NOT in effect yet: `" & n & "` is still executing its old code; the new version " &
                 "runs when it comes to its loop, or is called again\n"
  for n in r.soon:
    if n notin r.waiting and n notin r.ahead:
      result.add "soon in effect: `" & n & "` goes on in its new version with the next round of its loop\n"
  for (user, callee) in callsNew(s, r.stay):
    result.add "note: the old code of `" & user & "` can still call `" & callee & "`, and gets the new version of it\n"
  if asked and not waits:
    result.add "note: the program did not call `maybeHotCodeReload` within " & $(Patience div 1000) & " s\n"
  for n in patch.notes: result.add "note: " & n & "\n"
  for n in replaced:
    result.add "note: the file of the library `" & n & "` is another one now, and the program keeps " &
               "the one it loaded; a library with another name is loaded\n"

proc run(s: var Session; args: seq[string]) =
  let link = quoteShellCommand([nifasm(), "--live-state:" & s.state, "-o:" & s.exe, s.mainNif])
  if (onRaiseQuit execCmd(link)) != 0: die "failed: " & link
  remove s.request
  (s.libs, s.reloadState) = readRecord(s.state)
  attend s
  var c = start(s.exe, args)
  discard replacedLibs(c, s)
  while not c.ended:
    if serve(c): discard
    elif fileExists(s.request):
      let answer = handle(c, s)
      if not c.ended: release c, s
      if not c.ended: respond s, answer
    else: sleep 2
  ended s, c.exitCode

proc reload(s: Session; atCall: bool) =
  if not fileExists(s.state) or not isAttended(s): die "not running: " & s.mainNif
  remove s.response
  # `run` acts as soon as the file is there, so it has to be complete by then.
  onRaiseQuit writeFile(s.request & ".tmp", if atCall: "at-call" else: "")
  move s.request & ".tmp", s.request
  let start = getMonoTime()
  while not fileExists(s.response):
    # It can have answered before it ended, but not after.
    if not isAttended(s) and not fileExists(s.response):
      remove s.request
      die "no answer: `nifexec run` has ended"
    if (getMonoTime() - start).inSeconds > 120: die "no answer; is `nifexec run` still running?"
    sleep 2
  let answer = onRaiseQuit readFile(s.response)
  let nl = answer.find('\n')
  stdout.write answer.substr(nl + 1)
  quit onRaiseQuit parseInt(answer.substr(0, nl - 1))

proc main() =
  var cmd, mainNif, build = ""
  var args: seq[string] = @[]
  var rest = false
  var atCall = false
  for p in commandLineParams():
    if rest: args.add p
    elif p == "--": rest = true
    elif p == "--at-call": atCall = true
    elif p.startsWith("--build:"): build = p.substr(len("--build:"))
    elif p.startsWith("-"): die "unknown option: " & p
    elif cmd.len == 0:
      cmd = p
      rest = cmd == "probe"
    elif mainNif.len == 0: mainNif = p
    else: die "unexpected argument: " & p
  if cmd == "probe" and args.len > 0: probe args[0], args[1 .. ^1]
  if mainNif.len == 0 or cmd notin ["run", "reload"] or (atCall and cmd != "reload"):
    quit "usage: nifexec run [--build:CMD] main.asm.nif [-- args] | nifexec reload [--at-call] main.asm.nif"
  var s = session(onRaiseQuit absolutePath(mainNif), build)
  if cmd == "run": run(s, args) else: reload(s, atCall)

main()
