#
#           nifexec — running programs on Linux x86-64
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#

## The program is a traced child. It is STOPPED while it is written to, and the
## writes go through `/proc/PID/mem`, which reaches pages the child itself may only
## execute. `child_macos` offers the same procs.

import std / [sets, os, osproc, posix, strutils, syncio]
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

proc die*(msg: string) {.noreturn.} = quit "nifexec: " & msg

proc check(r: clong; what: string) =
  if r == -1: die what & ": " & osErrorMsg(osLastError())

type
  Child* = object
    ended*: bool
    exitCode*: int            ## once it has ended
    pid: Pid
    mem: cint                 ## `/proc/PID/mem`
    threads: HashSet[Pid]     ## the ones that have reported in
    stopping: bool            ## a stopped thread is to stay so
    stopped: HashSet[Pid]
    held: seq[(Pid, cint)]    ## signals to deliver when the program goes on
    helper: Pid               ## the build command, while there is one
    helperExit: int

proc writeMem*(c: Child; vaddr: uint64; data: openArray[byte]) =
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

proc start*(exe: string; args: seq[string]): Child =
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
  reserve result, LinuxLiveArea.textBase, LinuxLiveArea.textSize, PROT_READ or PROT_EXEC
  reserve result, LinuxLiveArea.dataBase, LinuxLiveArea.dataSize, PROT_READ or PROT_WRITE
  check ptrace(PTRACE_CONT, pid, 0, 0), "PTRACE_CONT"

proc serve*(c: var Child): bool =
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
      c.ended = true
      c.exitCode = code
    else:
      c.threads.excl pid

proc exec*(c: var Child; cmd, log: string): (string, int) =
  ## Run a shell command, with its output in `log`, while the program keeps running.
  let p = startProcess("/bin/sh", args = ["-c", "exec >" & quoteShell(log) & " 2>&1\n" & cmd],
                       options = {poParentStreams})
  c.helper = Pid(p.processID)
  while c.helper != 0 and not c.ended:
    if not serve(c): sleep 1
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

proc stopAll*(c: var Child) =
  c.stopping = true
  c.stopped.clear
  # One that has not reported in yet is stopped already, or about to be born so.
  for t in c.threads: discard tgkill(c.pid, t, SIGSTOP)
  while true:
    while not c.ended and serve(c): discard
    if c.ended: return
    var all = true
    for t in liveThreads(c):
      if t notin c.stopped: all = false
    if all: break
    sleep 0

proc resumeAll*(c: var Child) =
  c.stopping = false
  for t in c.stopped: check ptrace(PTRACE_CONT, t, 0, 0), "PTRACE_CONT"
  for (t, sig) in c.held: discard tgkill(c.pid, t, sig)
  c.held.setLen 0

proc codeAddresses*(c: Child): seq[uint64] =
  ## What the stopped threads execute, and every word of their stacks.
  var maps: seq[(uint64, uint64)] = @[]
  for line in lines("/proc/" & $c.pid & "/maps"):
    let r = line.split(' ', 1)[0].split('-')
    maps.add (uint64(parseHexInt(r[0])), uint64(parseHexInt(r[1])))
  result = @[]
  for t in c.stopped:
    var regs = default(UserRegs)
    check ptraceRegs(PTRACE_GETREGS, t, 0, regs), "PTRACE_GETREGS"
    result.add uint64(regs.rip)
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
          result.add w

proc redirect*(c: Child; jumps: openArray[(uint64, uint64)]) =
  ## Turn the nop at each old entry into a jump to the new one.
  for (old, new) in jumps:
    let disp = int64(new) - int64(old + uint64(LiveEntryNop.len))
    var jmp = [0xE9'u8, 0, 0, 0, 0]
    for i in 0 ..< 4: jmp[i + 1] = byte((disp shr (8 * i)) and 0xFF)
    writeMem c, old, jmp

proc bindImport*(c: Child; slot: uint64; name: string; known: uint64): bool = false
  ## A static executable has no dynamically linked procs.
