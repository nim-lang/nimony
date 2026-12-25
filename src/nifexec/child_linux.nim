#
#           nifexec — running programs on Linux x86-64
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#

## The program is a traced child. It is STOPPED while it is written to, and the
## writes go through `/proc/PID/mem`, which reaches pages the child itself may only
## execute. `child_macos` offers the same procs.

import std / [sets, tables, os, posix, strutils, dynlib, syncio]
import "../nifasm/core" / livestate
import "../nifasm/image" / framewalk

type
  UserRegs {.importc: "struct user_regs_struct", header: "<sys/user.h>".} = object
    rax, rbx, rcx, rdx, rsi, rdi, rbp, rsp, r8, r9, r10, r11, r12, r13, r14, r15: culonglong
    rip, orig_rax, fs_base: culonglong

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
    stopped: Table[Pid, cint] ## with the signal that stopped it, to go on with; 0 is none
    due: HashSet[Pid]         ## a SIGSTOP of ours has not been reported yet
    helper*: Pid              ## the build command, while there is one
    helperExit*: int

proc writeMem*(c: Child; vaddr: uint64; data: openArray[byte]) =
  var done = 0
  while done < data.len:
    let n = pwrite(c.mem, addr data[done], data.len - done, Off(vaddr) + Off(done))
    if n <= 0: die "cannot write to the program at 0x" & toHex(vaddr) & ": " & osErrorMsg(osLastError())
    done += n

proc readMem*(c: Child; vaddr: uint64; data: var openArray[byte]) =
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

proc start*(exe: string; args: seq[string]; ignoreInterrupt = false): Child =
  let argv = allocCStringArray(@[exe] & args)
  let pid = fork()
  if pid < 0: die "fork: " & osErrorMsg(osLastError())
  if pid == 0:
    if ignoreInterrupt: signal(SIGINT, SIG_IGN)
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
        c.stopped[pid] = 0
        return
    elif isEvent: discard
    elif sig == SIGSTOP and pid in c.due:
      # Late, if a signal of the program had stopped the thread already.
      c.due.excl pid
      if c.stopping:
        c.stopped[pid] = 0
        return
    elif c.stopping:
      # It stays where it is: going on with the signal is the only way to pass on
      # who sent it and the value that came with it.
      c.stopped[pid] = sig
      return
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
      c.due.excl pid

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
  for t in c.threads:
    if not c.due.containsOrIncl(t): discard tgkill(c.pid, t, SIGSTOP)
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
  for t, sig in c.stopped: check ptrace(PTRACE_CONT, t, 0, clong(sig)), "PTRACE_CONT"

proc procFile(c: Child; name: string): string =
  ## Of the stopped program. It is asked for by way of a thread that is there:
  ## once the first one has ended, `/proc/PID` shows no memory any more.
  result = "/proc/" & $c.pid & "/" & name
  for t in keys(c.stopped): return "/proc/" & $t & "/" & name

proc stacks*(c: Child): seq[StoppedStack] =
  ## Of the stopped threads.
  var maps: seq[(uint64, uint64)] = @[]
  for line in lines(procFile(c, "maps")):
    let r = line.split(' ', 1)[0].split('-')
    maps.add (uint64(parseHexInt(r[0])), uint64(parseHexInt(r[1])))
  result = @[]
  for t in keys(c.stopped):
    var regs = default(UserRegs)
    check ptraceRegs(PTRACE_GETREGS, t, 0, regs), "PTRACE_GETREGS"
    var s = StoppedStack(pc: uint64(regs.rip))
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
          s.words.add w
    result.add s

proc registers*(c: Child): seq[uint64] =
  result = @[]
  for t in keys(c.stopped):
    var r = default(UserRegs)
    check ptraceRegs(PTRACE_GETREGS, t, 0, r), "PTRACE_GETREGS"
    for x in [r.rax, r.rbx, r.rcx, r.rdx, r.rsi, r.rdi, r.rbp, r.r8, r.r9, r.r10, r.r11, r.r12,
              r.r13, r.r14, r.r15]: result.add uint64(x)

type
  FirstThread* = object
    pc*, sp*: uint64
    link*: uint64             ## where a call returns to that is not on the stack; 0 here
    stack*: seq[uint64]

proc firstThread*(c: Child): FirstThread =
  ## Of a stopped program. All 0 if the thread has ended.
  result = FirstThread()
  if not c.stopped.hasKey(c.pid): return
  var regs = default(UserRegs)
  check ptraceRegs(PTRACE_GETREGS, c.pid, 0, regs), "PTRACE_GETREGS"
  result.pc = uint64(regs.rip)
  result.sp = uint64(regs.rsp)
  for line in lines(procFile(c, "maps")):
    let r = line.split(' ', 1)[0].split('-')
    let last = uint64(parseHexInt(r[1]))
    if uint64(parseHexInt(r[0])) <= result.sp and result.sp < last:
      result.stack = newSeq[uint64](int(last - result.sp) div 8)
      if pread(c.mem, addr result.stack[0], result.stack.len * 8, Off(result.sp)) != result.stack.len * 8:
        die "cannot read the stack of the program"

proc callBefore*(c: Child; address: uint64): tuple[isCall: bool, target: uint64] =
  ## Can a call return to `address`? `target` is 0 if only the running program knew it.
  var b = default(array[5, byte])
  readMem c, address - 5, b
  if b[0] == 0xE8'u8:
    let disp = uint32(b[1]) or (uint32(b[2]) shl 8) or (uint32(b[3]) shl 16) or (uint32(b[4]) shl 24)
    # the bits of a signed number
    result = (true, address + uint64(int64(cast[int32](disp))))
  else: result = (b[3] == 0xFF'u8 and (b[4] and 0xF8'u8) == 0xD0'u8, 0'u64)

proc goOnAt*(c: Child; pc, sp: uint64) =
  ## The first thread calls the proc at `pc`, which must not return.
  var regs = default(UserRegs)
  check ptraceRegs(PTRACE_GETREGS, c.pid, 0, regs), "PTRACE_GETREGS"
  regs.rip = culonglong(pc)
  regs.rsp = culonglong(sp - 8)                    # as after a call
  regs.orig_rax = high(culonglong)                 # not in a system call
  check ptraceRegs(PTRACE_SETREGS, c.pid, 0, regs), "PTRACE_SETREGS"

proc kill*(c: Child) = discard kill(c.pid, SIGKILL)

proc touched(c: Child; at: uint64; pages: int): seq[bool] =
  ## Which of the pages of an anonymous mapping were ever used; the others are zero.
  result = newSeq[bool](pages)
  var entries = newSeq[uint64](pages)
  let f = open(cstring(procFile(c, "pagemap")), O_RDONLY)
  var got = 0
  if f >= 0:
    got = pread(f, addr entries[0], pages * 8, Off(at div 4096 * 8))
    discard close(f)
  for i in 0 ..< pages:
    # Bit 63: present, bit 62: swapped out. Without an answer a page counts as used.
    result[i] = got < (i + 1) * 8 or (entries[i] shr 62) != 0

iterator writableMemory*(c: Child; dataEnd: uint64): seq[uint64] =
  ## All the program can write to, without what is reserved for later (from `dataEnd`
  ## on), what is below the end of the first stack and what was never used. Nothing
  ## at all stands for a part that cannot be read.
  var regs = default(UserRegs)                     # all 0 when the first thread has ended
  if c.stopped.hasKey(c.pid): check ptraceRegs(PTRACE_GETREGS, c.pid, 0, regs), "PTRACE_GETREGS"
  for line in lines(procFile(c, "maps")):
    let f = line.splitWhitespace
    if f[1].startsWith("rw"):
      let r = f[0].split('-')
      var at = uint64(parseHexInt(r[0]))
      var last = uint64(parseHexInt(r[1]))
      if at >= LinuxLiveArea.dataBase and at < LinuxLiveArea.dataBase + LinuxLiveArea.dataSize:
        last = min(last, dataEnd)
      if uint64(regs.rsp) >= at and uint64(regs.rsp) < last: at = uint64(regs.rsp) and not 7'u64
      let anonymous = f[4] == "0"
      while at < last:
        # As much as one call can tell about, then the used runs in it.
        let stop = min(last, (at and not 4095'u64) + 0x400_0000'u64)
        let firstPage = at div 4096
        let pages = int((stop + 4095) div 4096 - firstPage)
        let used = if anonymous: touched(c, firstPage * 4096, pages) else: newSeq[bool](0)
        while at < stop:
          var till = at
          while till < stop and till - at < 0x10_0000'u64 and
              (not anonymous or used[int(till div 4096 - firstPage)]):
            till = min(stop, (till and not 4095'u64) + 4096)
          if till == at: at = min(stop, (at and not 4095'u64) + 4096)
          else:
            var words = newSeq[uint64](int(till - at) div 8)
            if pread(c.mem, addr words[0], words.len * 8, Off(at)) != words.len * 8: words.setLen 0
            yield words
            at = till

proc redirect*(c: Child; jumps: openArray[(uint64, uint64)]) =
  ## Turn the nop at each old entry into a jump to the new one.
  for (old, new) in jumps:
    let disp = int64(new) - int64(old + uint64(LiveEntryNop.len))
    var jmp = [0xE9'u8, 0, 0, 0, 0]
    for i in 0 ..< 4: jmp[i + 1] = byte((disp shr (8 * i)) and 0xFF)
    writeMem c, old, jmp

proc workDir*(c: Child): string =
  ## Where the program looks for a file with a relative path; empty if it is about to end.
  ## All threads share it, and the first one may be gone.
  result = ""
  var buf = newString(4096)
  for t in c.threads:
    let n = readlink(cstring("/proc/" & $t & "/cwd"), cstring(buf), buf.len)
    if n > 0: return buf.substr(0, n - 1)

proc libraryAt(maps: string; address: uint64): (string, uint64) =
  ## The file mapped at `address`, and where its first part is.
  result = ("", 0'u64)
  for line in lines(maps):
    let f = line.splitWhitespace(5)
    if f.len == 6:
      let r = f[0].split('-')
      let first = uint64(parseHexInt(r[0]))
      if f[5] != result[0]: result = (f[5], first)
      if first <= address and address < uint64(parseHexInt(r[1])): return
  result = ("", 0'u64)

proc bindImport*(c: Child; slot: uint64; name: string; known: uint64): bool =
  ## Fill the slot of an extern. The program has the address already if it was linked
  ## with `name`. Otherwise ours tells it: the C library is the same file in both, only
  ## at another place. (A static executable has no externs.)
  var bytes = default(array[8, byte])
  if known != 0: readMem c, known, bytes
  else:
    var address = symAddr(loadLib(), cstring(name))
    if address == nil:
      let libm = loadLib("libm.so.6")
      if libm != nil: address = symAddr(libm, cstring(name))
    if address == nil: return false
    let ours = cast[uint64](address)               # cast: only the number is of use, for another process
    let (path, base) = libraryAt("/proc/self/maps", ours)
    var there = 0'u64
    for line in lines(procFile(c, "maps")):
      let f = line.splitWhitespace(5)
      if there == 0 and f.len == 6 and f[5] == path: there = uint64(parseHexInt(f[0].split('-')[0]))
    if path.len == 0 or there == 0: return false
    let value = ours - base + there
    for i in 0 ..< 8: bytes[i] = byte((value shr (8 * i)) and 0xFF)
  writeMem c, slot, bytes
  result = true
