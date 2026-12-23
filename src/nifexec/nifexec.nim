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
## writable code page. The child is STOPPED while it is written to, and the
## writes go through `/proc/PID/mem`, which reaches pages the child itself may
## only execute. All a proc contributes is the 5-byte nop it starts with.

when not defined(linux) or not defined(amd64):
  {.error: "nifexec is implemented for Linux x86-64 only".}

import std / [tables, sets, os, osproc, posix, strutils, monotimes, times, syncio]
import "../nifasm/core" / livestate

type
  UserRegs {.importc: "struct user_regs_struct", header: "<sys/user.h>".} = object
    rax, rdi, rsi, rdx, r10, r8, r9, rip, rsp, orig_rax, fs_base: culonglong

var
  PTRACE_TRACEME {.importc, header: "<sys/ptrace.h>".}: cint
  PTRACE_CONT {.importc, header: "<sys/ptrace.h>".}: cint
  PTRACE_SINGLESTEP {.importc, header: "<sys/ptrace.h>".}: cint
  PTRACE_GETREGS {.importc, header: "<sys/ptrace.h>".}: cint
  PTRACE_SETREGS {.importc, header: "<sys/ptrace.h>".}: cint
  PTRACE_SETOPTIONS {.importc, header: "<sys/ptrace.h>".}: cint
  PTRACE_O_EXITKILL {.importc, header: "<sys/ptrace.h>".}: clong
  PTRACE_O_TRACECLONE {.importc, header: "<sys/ptrace.h>".}: clong
  WALL {.importc: "__WALL", header: "<sys/wait.h>".}: cint
  MAP_FIXED_NOREPLACE {.importc, header: "<sys/mman.h>".}: cint
  MAP_NORESERVE {.importc, header: "<sys/mman.h>".}: cint

proc ptrace(req: cint; pid: Pid; a, data: clong): clong {.importc, header: "<sys/ptrace.h>".}
proc ptraceRegs(req: cint; pid: Pid; a: clong; regs: var UserRegs): clong {.
  importc: "ptrace", header: "<sys/ptrace.h>".}

proc tgkill(process, thread: Pid; sig: cint): cint {.importc, header: "<signal.h>".}

proc die(msg: string) {.noreturn.} = quit "nifexec: " & msg

proc check(r: clong; what: string) =
  if r == -1: die what & ": " & osErrorMsg(osLastError())

type
  Child = object
    pid: Pid
    mem: cint                 ## `/proc/PID/mem`
    threads: HashSet[Pid]     ## the ones that have reported in
    stopping: bool            ## a stopped thread is to stay so
    stopped: HashSet[Pid]
    held: seq[(Pid, cint)]    ## signals to deliver when the program goes on
    helper: Pid               ## the build command, while there is one
    helperExit: int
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

proc writeMem(c: Child; vaddr: uint64; data: openArray[byte]) =
  var done = 0
  while done < data.len:
    let n = pwrite(c.mem, addr data[done], data.len - done, Off(vaddr) + Off(done))
    if n <= 0: die "cannot write to the program at 0x" & toHex(vaddr) & ": " & osErrorMsg(osLastError())
    done += n

proc readMem(c: Child; vaddr: uint64; data: var openArray[byte]) =
  if pread(c.mem, addr data[0], data.len, Off(vaddr)) != data.len:
    die "cannot read the program at 0x" & toHex(vaddr) & ": " & osErrorMsg(osLastError())

proc waitStop(c: Child; what: string): cint =
  ## The signal the child stopped with.
  var status: cint = 0
  if waitpid(c.pid, status, 0) != c.pid: die what & ": " & osErrorMsg(osLastError())
  if not WIFSTOPPED(status): die what & ": the program ended"
  result = WSTOPSIG(status)

proc reserve(c: Child; vaddr, size: uint64; prot: cint) =
  ## Have the child (stopped at its entry point) map one reserved area.
  var saved, regs = default(UserRegs)
  check ptraceRegs(PTRACE_GETREGS, c.pid, 0, saved), "PTRACE_GETREGS"
  var code = [0'u8, 0'u8]
  readMem c, uint64(saved.rip), code
  writeMem c, uint64(saved.rip), [0x0F'u8, 0x05'u8]      # syscall
  regs = saved
  regs.rax = culonglong(9)                               # mmap
  regs.rdi = culonglong(vaddr)
  regs.rsi = culonglong(size)
  regs.rdx = culonglong(prot)
  regs.r10 = culonglong(MAP_PRIVATE or MAP_ANONYMOUS or MAP_FIXED_NOREPLACE or MAP_NORESERVE)
  regs.r8 = high(culonglong)
  regs.r9 = 0
  regs.orig_rax = high(culonglong)
  check ptraceRegs(PTRACE_SETREGS, c.pid, 0, regs), "PTRACE_SETREGS"
  check ptrace(PTRACE_SINGLESTEP, c.pid, 0, 0), "PTRACE_SINGLESTEP"
  discard waitStop(c, "reserving memory")
  check ptraceRegs(PTRACE_GETREGS, c.pid, 0, regs), "PTRACE_GETREGS"
  if uint64(regs.rax) != vaddr:
    die "the program could not reserve memory at 0x" & toHex(vaddr)
  writeMem c, uint64(saved.rip), code
  check ptraceRegs(PTRACE_SETREGS, c.pid, 0, saved), "PTRACE_SETREGS"

proc start(exe: string; args: seq[string]): Child =
  let argv = allocCStringArray(@[exe] & args)
  let pid = fork()
  if pid < 0: die "fork: " & osErrorMsg(osLastError())
  if pid == 0:
    if ptrace(PTRACE_TRACEME, 0, 0, 0) != -1: discard execv(cstring(exe), argv)
    exitnow 127
  deallocCStringArray argv
  result = Child(pid: pid, mem: -1, threads: toHashSet([pid]))
  discard waitStop(result, "starting " & exe)            # the exec itself
  check ptrace(PTRACE_SETOPTIONS, pid, 0, PTRACE_O_EXITKILL or PTRACE_O_TRACECLONE), "PTRACE_SETOPTIONS"
  result.mem = open(cstring("/proc/" & $pid & "/mem"), O_RDWR or O_CLOEXEC)
  if result.mem < 0: die "cannot open the program's memory: " & osErrorMsg(osLastError())
  reserve result, LiveTextBase, LiveTextSize, PROT_READ or PROT_EXEC
  reserve result, LiveDataBase, LiveDataSize, PROT_READ or PROT_WRITE
  check ptrace(PTRACE_CONT, pid, 0, 0), "PTRACE_CONT"

proc respond(s: Session; answer: string) =
  writeFile s.response & ".tmp", answer
  removeFile s.request
  moveFile s.response & ".tmp", s.response

proc ended(s: Session; code: int) {.noreturn.} =
  if fileExists(s.request): respond s, "1\nthe program ended\n"
  quit code

proc serve(c: var Child; s: Session): bool =
  ## Deal with one thing that happened to the program, if there is any. This has
  ## to go on during a build: a thread that has something to report waits for us.
  var status: cint = 0
  let pid = waitpid(Pid(-1), status, WNOHANG or WALL)
  if pid < 0: die "waitpid: " & osErrorMsg(osLastError())
  if pid == 0: return false
  result = true
  if WIFSTOPPED(status):
    let sig = WSTOPSIG(status)
    let isEvent = (status shr 16) != 0             # it has started a thread
    var deliver = 0.cint
    if not c.threads.containsOrIncl(pid):
      # A new thread is born stopped.
      if c.stopping:
        c.stopped.incl pid
        return
    elif isEvent: discard
    elif c.stopping and sig == SIGSTOP:
      c.stopped.incl pid
      return
    elif c.stopping: c.held.add (pid, sig)
    else: deliver = sig                            # the program's own business
    check ptrace(PTRACE_CONT, pid, 0, clong(deliver)), "PTRACE_CONT"
  else:
    let code = if WIFEXITED(status): int(WEXITSTATUS(status)) else: 128 + int(WTERMSIG(status))
    if pid == c.helper:
      c.helper = 0
      c.helperExit = code
    elif pid == c.pid:
      if WIFSIGNALED(status):
        stderr.writeLine "nifexec: the program was killed by signal " & $WTERMSIG(status)
      ended s, code
    else:
      c.threads.excl pid

proc exec(c: var Child; s: Session; cmd: string): (string, int) =
  ## Run a shell command while the program keeps running.
  let log = s.response & ".log"
  let p = startProcess("/bin/sh", args = ["-c", "exec >" & quoteShell(log) & " 2>&1\n" & cmd],
                       options = {poParentStreams})
  c.helper = Pid(p.processID)
  while c.helper != 0:
    if not serve(c, s): sleep 1
  result = (readFile(log), c.helperExit)
  removeFile log

proc liveThreads(c: Child): seq[Pid] =
  ## Without the ones that have ended and only wait for the rest of the process.
  result = @[]
  for _, dir in walkDir("/proc/" & $c.pid & "/task"):
    var stat = ""
    try: stat = readFile(dir / "stat")
    except IOError: continue                       # gone in the meantime
    # `tid (name) state …`, and the name may contain anything
    if stat.substr(stat.rfind(')') + 2, stat.rfind(')') + 2) notin ["Z", "X"]:
      result.add Pid(parseInt(dir.extractFilename))

proc stopAll(c: var Child; s: Session) =
  c.stopping = true
  c.stopped.clear
  # One that has not reported in yet is stopped already, or about to be born so.
  for t in c.threads: discard tgkill(c.pid, t, SIGSTOP)
  while true:
    while serve(c, s): discard
    var all = true
    for t in liveThreads(c):
      if t notin c.stopped: all = false
    if all: break
    sleep 0

proc resumeAll(c: var Child) =
  c.stopping = false
  for t in c.stopped: check ptrace(PTRACE_CONT, t, 0, 0), "PTRACE_CONT"
  for (t, sig) in c.held: discard tgkill(c.pid, t, sig)
  c.held.setLen 0

proc stillRunning(c: Child; s: Session): seq[string] =
  ## The procs a stopped thread executes in a version that differs from the
  ## newest one. A new version is reached by CALLING it, so a loop that never
  ## returns goes on as it was; the user has to hear about that instead of a
  ## plain "applied". Every word of a stack that points into old code counts as a
  ## return address: a stale one can cause a needless note, never hide a needed
  ## one.
  result = @[]
  var maps: seq[(uint64, uint64)] = @[]
  for line in lines("/proc/" & $c.pid & "/maps"):
    let r = line.split(' ', 1)[0].split('-')
    maps.add (uint64(parseHexInt(r[0])), uint64(parseHexInt(r[1])))
  var words: seq[uint64] = @[]
  for t in c.stopped:
    var regs = default(UserRegs)
    check ptraceRegs(PTRACE_GETREGS, t, 0, regs), "PTRACE_GETREGS"
    words.add uint64(regs.rip)
    let sp = uint64(regs.rsp)
    for (first, last) in maps:
      if first <= sp and sp < last:
        # The kernel merges neighbouring stacks into one mapping. A thread's own
        # ends where its thread-local block starts.
        let tls = uint64(regs.fs_base)
        let top = if sp < tls and tls < last: tls else: last
        var stack = newSeq[byte](int(top - sp))
        readMem c, sp, stack
        for i in countup(0, stack.len - 8, 8):
          var w = 0'u64
          for k in 0 ..< 8: w = w or (uint64(stack[i + k]) shl (8 * k))
          words.add w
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
  for (old, new) in p.jumps:
    let disp = int64(new) - int64(old + uint64(LiveEntryNop.len))
    var jmp = [0xE9'u8, 0, 0, 0, 0]
    for i in 0 ..< 4: jmp[i + 1] = byte((disp shr (8 * i)) and 0xFF)
    writeMem c, old, jmp
  result.waiting = stillRunning(c, s)

proc ms(a, b: MonoTime): string = formatFloat((b - a).inMicroseconds.float / 1000, ffDecimal, 1) & " ms"

proc handle(c: var Child; s: var Session): string =
  ## One reload, as the text of its response; the first line is the exit code.
  let t0 = getMonoTime()
  if s.build.len > 0:
    let (o, code) = exec(c, s, s.build)
    if code != 0: return "1\nthe build failed, the program runs on unchanged\n" & o
  let t1 = getMonoTime()
  let (o, code) = exec(c, s, quoteShellCommand([nifasm(), "--live-state:" & s.state, "--live-patch",
                                                "-o:" & s.patch, s.mainNif]))
  if code == 3: return "3\n" & o
  if code != 0: return "1\nnifasm failed, the program runs on unchanged\n" & o
  let patch = readPatch(s)
  let t2 = getMonoTime()
  stopAll c, s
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
  while true:
    if serve(c, s): discard
    elif fileExists(s.request): respond s, handle(c, s)
    else: sleep 2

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
