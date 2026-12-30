#
#           nifexec — running programs on Linux x86-64
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#

## The program is a traced child. It is STOPPED while it is written to, and the
## writes go through `/proc/PID/mem`, which reaches pages the child itself may only
## execute. `child_macos` offers the same procs.

when defined(nimony):
  {.feature: "lenientnils".}

import std / [tables, os, posix, strutils, dynlib, syncio, dirs]
from std / paths import `$`
import "../nifasm/core" / livestate
import "../nifasm/image" / framewalk
import tracedthreads, hostcalls

include ".." / lib / compat2          # path

# Nothing here comes from a C header, so that the native backend compiles it, too.
# `livetester` compares the layout and the values with the headers.

type
  UserRegs = object           ## `struct user_regs_struct`
    r15, r14, r13, r12, rbp, rbx, r11, r10, r9, r8, rax, rcx, rdx, rsi, rdi: uint64
    orig_rax, rip, cs, eflags, rsp, ss, fs_base, gs_base, ds, es, fs, gs: uint64
  UserFpRegs = object         ## `struct user_fpregs_struct`
    cwd, swd, ftw, fop: uint16
    rip, rdp: uint64
    mxcsr, mxcr_mask: uint32
    st_space: array[32, uint32]
    xmm_space: array[64, uint32]
    padding: array[24, uint32]

const
  PTRACE_TRACEME = 0.cint
  PTRACE_CONT = 7.cint
  PTRACE_SINGLESTEP = 9.cint
  PTRACE_GETREGS = 12.cint
  PTRACE_SETREGS = 13.cint
  PTRACE_GETFPREGS = 14.cint
  PTRACE_SETOPTIONS = 0x4200.cint
  PTRACE_O_TRACECLONE = 0x8.clong
  PTRACE_O_EXITKILL = 0x100000.clong
  WALL = 0x40000000.cint      ## `__WALL`
  MAP_FIXED_NOREPLACE = 0x100000.cint
  MAP_NORESERVE = 0x4000.cint

proc ptrace(req: cint; pid: Pid; a, data: clong): clong {.importc.}
template ptraceRegs(req: cint; pid: Pid; a: clong; regs: untyped): clong =
  ptrace(req, pid, a, cast[clong](addr regs))      # cast: the last argument is a number or an address

proc tgkill(process, thread: Pid; sig: cint): cint {.importc.}

proc die*(msg: string) {.noreturn.} = quit "nifexec: " & msg

template check(call: clong; what: string) =
  let r = pcall(call)
  if r < 0: die what & ": " & errorText(r)

type
  Child* = object
    ended*: bool
    exitCode*: int            ## once it has ended
    pid: Pid
    mem: cint                 ## `/proc/PID/mem`
    threads: Table[Pid, TracedThread] ## the ones that have reported in
    stopping: bool            ## a stopped thread is to stay so
    helper*: Pid              ## the build command, while there is one
    helperExit*: int

proc writeMem*(c: Child; vaddr: uint64; data: openArray[byte]) =
  var done = 0
  while done < data.len:
    let n = pcall pwrite(c.mem, addr data[done], data.len - done, Off(vaddr) + Off(done))
    if n <= 0: die "cannot write to the program at 0x" & toHex(vaddr) & ": " & errorText(n)
    done += int(n)

proc readMem*(c: Child; vaddr: uint64; data: var openArray[byte]) =
  let n = pcall pread(c.mem, addr data[0], data.len, Off(vaddr))
  if n != data.len: die "cannot read the program at 0x" & toHex(vaddr) & ": " & errorText(n)

proc waitStop(c: Child; what: string): cint =
  ## The signal the child stopped with.
  var status: cint = 0
  let r = pcall waitpid(c.pid, status, 0)
  if r < 0: die what & ": " & errorText(r)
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
  regs.rax = uint64(9)                               # mmap
  regs.rdi = uint64(vaddr)
  regs.rsi = uint64(size)
  regs.rdx = uint64(prot)
  regs.r10 = uint64(MAP_PRIVATE or MAP_ANONYMOUS or MAP_FIXED_NOREPLACE or MAP_NORESERVE)
  regs.r8 = high(uint64)
  regs.r9 = 0
  regs.orig_rax = high(uint64)
  check ptraceRegs(PTRACE_SETREGS, c.pid, 0, regs), "PTRACE_SETREGS"
  check ptrace(PTRACE_SINGLESTEP, c.pid, 0, 0), "PTRACE_SINGLESTEP"
  discard waitStop(c, "reserving memory")
  check ptraceRegs(PTRACE_GETREGS, c.pid, 0, regs), "PTRACE_GETREGS"
  if uint64(regs.rax) != vaddr:
    die "the program could not reserve memory at 0x" & toHex(vaddr)
  writeMem c, uint64(saved.rip), code
  check ptraceRegs(PTRACE_SETREGS, c.pid, 0, saved), "PTRACE_SETREGS"

proc start*(exe: string; args: seq[string]): Child =
  var argv = initArgList(exe, args)
  var path = exe
  let pid = Pid(pcall fork())
  if pid < 0: die "fork: " & errorText(clong(pid))
  if pid == 0:
    if pcall(ptrace(PTRACE_TRACEME, 0, 0, 0)) == 0: discard execv(path.toCString, raw(argv))
    exitnow 127
  result = Child(pid: pid, mem: -1, threads: toTable({pid: TracedThread(known: true)}))
  discard waitStop(result, "starting " & exe)            # the exec itself
  check ptrace(PTRACE_SETOPTIONS, pid, 0, PTRACE_O_EXITKILL or PTRACE_O_TRACECLONE), "PTRACE_SETOPTIONS"
  var memory = "/proc/" & $pid & "/mem"
  result.mem = cint(pcall open(memory.toCString, O_RDWR or O_CLOEXEC))
  if result.mem < 0: die "cannot open the program's memory: " & errorText(clong(result.mem))
  reserve result, LinuxLiveArea.textBase, LinuxLiveArea.textSize, PROT_READ or PROT_EXEC
  reserve result, LinuxLiveArea.dataBase, LinuxLiveArea.dataSize, PROT_READ or PROT_WRITE
  check ptrace(PTRACE_CONT, pid, 0, 0), "PTRACE_CONT"

proc serve*(c: var Child): bool =
  ## Deal with one thing that happened to the program, if there is any. This has
  ## to go on during a build: a thread that has something to report waits for us.
  var status: cint = 0
  let pid = Pid(pcall waitpid(Pid(-1), status, WNOHANG or WALL))
  if pid < 0: die "waitpid: " & errorText(clong(pid))
  if pid == 0: return false
  result = true
  if WIFSTOPPED(status):
    let sig = WSTOPSIG(status)
    let what =
      if (status shr 16) != 0: hasStarted          # PTRACE_EVENT_CLONE
      elif sig == SIGSTOP: gotStop
      else: gotSignal
    case reported(c.threads.mgetOrPut(pid, TracedThread()), what, sig, c.stopping)
    of stay: discard
    of goOn: check ptrace(PTRACE_CONT, pid, 0, 0), "PTRACE_CONT"
    of goOnWithSignal: check ptrace(PTRACE_CONT, pid, 0, clong(sig)), "PTRACE_CONT"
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
      c.threads.del pid

proc liveThreads(c: Child): seq[Pid] =
  ## Without the ones that have ended and only wait for the rest of the process.
  result = @[]
  try:
    for _, entry in walkDir(path("/proc/" & $c.pid & "/task")):
      let dir = $entry
      var stat = ""
      try: stat = readFile(dir / "stat")
      except: continue                               # gone in the meantime
      # `tid (name) state …`, and the name may contain anything
      if stat.substr(stat.rfind(')') + 2, stat.rfind(')') + 2) notin ["Z", "X"]:
        result.add Pid(parseInt(dir.extractFilename))
  except: die "cannot list the threads of the program"

proc stopAll*(c: var Child) =
  c.stopping = true
  # One that has not reported in yet is stopped already, or about to be born so.
  for pid, t in mpairs(c.threads):
    if needsStop(t): discard tgkill(c.pid, pid, SIGSTOP)
  while true:
    while not c.ended and serve(c): discard
    if c.ended: return
    var all = true
    for t in liveThreads(c):
      if not c.threads.getOrDefault(t).stopped: all = false
    if all: break
    sleep 0

proc resumeAll*(c: var Child) =
  c.stopping = false
  for pid, t in mpairs(c.threads):
    if t.stopped: check ptrace(PTRACE_CONT, pid, 0, clong(resume(t))), "PTRACE_CONT"

iterator stoppedThreads(c: Child): Pid =
  for pid, t in c.threads:
    if t.stopped: yield pid

proc procFile(c: Child; name: string): string =
  ## Of the stopped program. It is asked for by way of a thread that is there:
  ## once the first one has ended, `/proc/PID` shows no memory any more.
  result = "/proc/" & $c.pid & "/" & name
  for t in stoppedThreads(c): return "/proc/" & $t & "/" & name

proc stacks*(c: Child): seq[StoppedStack] =
  ## Of the stopped threads.
  var maps: seq[(uint64, uint64)] = @[]
  for line in lines(procFile(c, "maps")):
    let r = line.split(' ', 1)[0].split('-')
    maps.add (hexNumber(r[0]), hexNumber(r[1]))
  result = @[]
  for t in stoppedThreads(c):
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
  for t in stoppedThreads(c):
    var r = default(UserRegs)
    check ptraceRegs(PTRACE_GETREGS, t, 0, r), "PTRACE_GETREGS"
    for x in [r.rax, r.rbx, r.rcx, r.rdx, r.rsi, r.rdi, r.rbp, r.r8, r.r9, r.r10, r.r11, r.r12,
              r.r13, r.r14, r.r15]: result.add uint64(x)
    var v = default(UserFpRegs)
    check ptraceRegs(PTRACE_GETFPREGS, t, 0, v), "PTRACE_GETFPREGS"
    for i in 0 ..< 32: result.add uint64(v.xmm_space[2*i]) or (uint64(v.xmm_space[2*i + 1]) shl 32)

proc touched(c: Child; at: uint64; pages: int): seq[bool] =
  ## Which of the pages of an anonymous mapping were ever used; the others are zero.
  result = newSeq[bool](pages)
  var entries = newSeq[uint64](pages)
  var pagemap = procFile(c, "pagemap")
  let f = open(pagemap.toCString, O_RDONLY)
  var got = 0
  if f >= 0:
    got = pread(f, addr entries[0], pages * 8, Off(at div 4096 * 8))
    discard close(f)
  for i in 0 ..< pages:
    # Bit 63: present, bit 62: swapped out. Without an answer a page counts as used.
    result[i] = got < (i + 1) * 8 or (entries[i] shr 62) != 0

iterator writableMemory*(c: Child; dataEnd: uint64): seq[uint64] {.sideEffect.} =
  ## All the program can write to, without what is reserved for later (from `dataEnd`
  ## on), what is below the end of the first stack and what was never used. Nothing
  ## at all stands for a part that cannot be read. A stack the program made itself can
  ## have anything below it, so there only the one of the system is cut.
  var regs = default(UserRegs)                     # all 0 when the first thread has ended
  if c.threads.getOrDefault(c.pid).stopped: check ptraceRegs(PTRACE_GETREGS, c.pid, 0, regs), "PTRACE_GETREGS"
  for line in lines(procFile(c, "maps")):
    let f = line.splitWhitespace
    if f[1].startsWith("rw"):
      let r = f[0].split('-')
      var at = hexNumber(r[0])
      var last = hexNumber(r[1])
      if at >= LinuxLiveArea.dataBase and at < LinuxLiveArea.dataBase + LinuxLiveArea.dataSize:
        last = min(last, dataEnd)
      if f.len > 5 and f[5] == "[stack]" and uint64(regs.rsp) >= at and uint64(regs.rsp) < last:
        at = uint64(regs.rsp) and not 7'u64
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
  var buf {.noinit.}: array[4096, char]
  for t in keys(c.threads):
    var link = "/proc/" & $t & "/cwd"
    # cast: a buffer of bytes, which `readlink` does not terminate
    let n = readlink(link.toCString, cast[cstring](addr buf[0]), buf.len)
    if n > 0:
      for i in 0 ..< n: result.add buf[i]
      return

proc libraryAt(maps: string; address: uint64): (string, uint64) =
  ## The file mapped at `address`, and where its first part is.
  result = ("", 0'u64)
  for line in lines(maps):
    let f = line.splitWhitespace(5)
    if f.len == 6:
      let r = f[0].split('-')
      let first = hexNumber(r[0])
      if f[5] != result[0]: result = (f[5], first)
      if first <= address and address < hexNumber(r[1]): return
  result = ("", 0'u64)

proc bindImport*(c: Child; slot: uint64; name: string; known: uint64): bool =
  ## Fill the slot of an extern. The program has the address already if it was linked
  ## with `name`. Otherwise ours tells it: the C library is the same file in both, only
  ## at another place. (A static executable has no externs.)
  var bytes = default(array[8, byte])
  if known != 0: readMem c, known, bytes
  else:
    var symbol = name
    var address = symAddr(loadLib(), symbol.toCString)
    if address == nil:
      let libm = loadLib("libm.so.6")
      if libm != nil: address = symAddr(libm, symbol.toCString)
    if address == nil: return false
    let ours = cast[uint64](address)               # cast: only the number is of use, for another process
    let (path, base) = libraryAt("/proc/self/maps", ours)
    var there = 0'u64
    for line in lines(procFile(c, "maps")):
      let f = line.splitWhitespace(5)
      if there == 0 and f.len == 6 and f[5] == path: there = hexNumber(f[0].split('-')[0])
    if path.len == 0 or there == 0: return false
    let value = ours - base + there
    for i in 0 ..< 8: bytes[i] = byte((value shr (8 * i)) and 0xFF)
  writeMem c, slot, bytes
  result = true
