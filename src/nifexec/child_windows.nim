#
#           nifexec — running programs on Windows x86-64
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#

## The program is an ordinary child process, not a debuggee: a debugger can still be
## attached to it. Its threads are suspended while it is written to. It is in a job that
## ends with us, so it never outlives `nifexec`. `child_linux` offers the same procs.

import std / [tables, os, strutils, syncio, widestrs]
import "../nifasm/core" / livestate
import "../nifasm/image" / framewalk

{.passC: "-D_WIN32_WINNT=0x0A00".}

type
  Handle = pointer
  Bool = int32
  Context {.importc: "CONTEXT", header: "<windows.h>".} = object
    ContextFlags: uint32
    Rax, Rcx, Rdx, Rbx, Rsp, Rbp, Rsi, Rdi, R8, R9, R10, R11, R12, R13, R14, R15, Rip: uint64
  Region {.importc: "MEMORY_BASIC_INFORMATION", header: "<windows.h>".} = object
    BaseAddress, AllocationBase: pointer
    RegionSize: csize_t
    State, Protect: uint32
  Address64 {.importc: "ADDRESS64", header: "<dbghelp.h>".} = object
    Offset: uint64
    Mode: cint
  StackFrame64 {.importc: "STACKFRAME64", header: "<dbghelp.h>".} = object
    AddrPC, AddrFrame, AddrStack: Address64
  ModuleEntry {.importc: "MODULEENTRY32W", header: "<tlhelp32.h>".} = object
    dwSize: uint32
    modBaseAddr: ptr uint8
    szModule: array[256, Utf16Char]
  StartupInfo {.importc: "STARTUPINFOW", header: "<windows.h>".} = object
    cb, dwFlags: uint32
    hStdInput, hStdOutput, hStdError: Handle
  ProcessInfo {.importc: "PROCESS_INFORMATION", header: "<windows.h>".} = object
    hProcess, hThread: Handle
    dwProcessId, dwThreadId: uint32
  JobBasicLimits {.importc: "JOBOBJECT_BASIC_LIMIT_INFORMATION", header: "<windows.h>".} = object
    LimitFlags: uint32
  JobLimits {.importc: "JOBOBJECT_EXTENDED_LIMIT_INFORMATION", header: "<windows.h>".} = object
    BasicLimitInformation: JobBasicLimits
  ProcessBasics {.importc: "PROCESS_BASIC_INFORMATION", header: "<winternl.h>".} = object
    PebBaseAddress: pointer

const
  CREATE_SUSPENDED = 0x4'u32
  CREATE_NEW_PROCESS_GROUP = 0x200'u32
  STARTF_USESTDHANDLES = 0x100'u32
  HANDLE_FLAG_INHERIT = 1'u32
  MEM_COMMIT = 0x1000'u32
  MEM_RESERVE = 0x2000'u32
  MEM_RELEASE = 0x8000'u32
  PAGE_READWRITE = 0x04'u32
  PAGE_WRITECOPY = 0x08'u32
  PAGE_EXECUTE_READ = 0x20'u32
  PAGE_EXECUTE_READWRITE = 0x40'u32
  PAGE_EXECUTE_WRITECOPY = 0x80'u32
  PAGE_GUARD = 0x100'u32
  CONTEXT_CONTROL = 0x10_0001'u32
  CONTEXT_CONTROL_INTEGER = 0x10_0003'u32
  CONTEXT_FULL = 0x10_000B'u32
  TH32CS_SNAPMODULE = 8'u32
  # suspend, get and set the context, ask for the id
  ThreadRights = 0x2'u32 or 0x8'u32 or 0x10'u32 or 0x800'u32
  JobObjectExtendedLimitInformation = 9.cint
  JOB_OBJECT_LIMIT_SILENT_BREAKAWAY_OK = 0x1000'u32
  JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE = 0x2000'u32
  ERROR_BAD_LENGTH = 24

{.push stdcall, dynlib: "kernel32", importc.}
proc CreateProcessW(app, cmd: WideCString; pa, ta: pointer; inherit: Bool; flags: uint32;
                    env: pointer; dir: WideCString; si: var StartupInfo; pi: var ProcessInfo): Bool
proc GetStdHandle(which: int32): Handle
proc SetHandleInformation(h: Handle; mask, flags: uint32): Bool
proc CreateJobObjectW(sa, name: pointer): Handle
proc SetInformationJobObject(job: Handle; class: cint; info: pointer; size: uint32): Bool
proc AssignProcessToJobObject(job, process: Handle): Bool
proc VirtualAllocEx(p: Handle; at: pointer; size: csize_t; kind, prot: uint32): pointer
proc VirtualFreeEx(p: Handle; at: pointer; size: csize_t; kind: uint32): Bool
proc VirtualProtectEx(p: Handle; at: pointer; size: csize_t; prot: uint32; old: var uint32): Bool
proc VirtualQueryEx(p: Handle; at: pointer; info: var Region; size: csize_t): csize_t
proc ReadProcessMemory(p: Handle; at, buf: pointer; size: csize_t; got: var csize_t): Bool
proc WriteProcessMemory(p: Handle; at, buf: pointer; size: csize_t; got: var csize_t): Bool
proc FlushInstructionCache(p: Handle; at: pointer; size: csize_t): Bool
proc CreateToolhelp32Snapshot(flags, pid: uint32): Handle
proc Module32FirstW(s: Handle; e: var ModuleEntry): Bool
proc Module32NextW(s: Handle; e: var ModuleEntry): Bool
proc GetThreadId(t: Handle): uint32
proc SuspendThread(t: Handle): uint32
proc ResumeThread(t: Handle): uint32
proc GetThreadContext(t: Handle; c: var Context): Bool
proc SetThreadContext(t: Handle; c: var Context): Bool
proc CreateRemoteThread(p: Handle; sa: pointer; stack: csize_t; start, arg: pointer;
                        flags: uint32; tid: pointer): Handle
proc WaitForSingleObject(h: Handle; ms: uint32): uint32
proc GetExitCodeProcess(p: Handle; code: var uint32): Bool
proc TerminateProcess(p: Handle; code: uint32): Bool
proc CloseHandle(h: Handle): Bool
proc LoadLibraryW(name: WideCString): Handle
proc GetModuleHandleW(name: WideCString): Handle
proc GetModuleHandleExW(flags: uint32; at: pointer; m: var Handle): Bool
proc GetModuleFileNameW(m: Handle; buf: ptr Utf16Char; size: uint32): uint32
proc GetProcAddress(m: Handle; name: cstring): pointer
{.pop.}
proc NtQueryInformationProcess(p: Handle; class: cint; info: pointer; size: uint32;
                               got: pointer): int32 {.stdcall, dynlib: "ntdll", importc.}

let InvalidHandle = cast[Handle](-1)     # cast: what the API calls it

proc NtGetNextThread(p, after: Handle; rights, attributes, flags: uint32;
                     next: var Handle): int32 {.stdcall, dynlib: "ntdll", importc.}
{.push stdcall, dynlib: "dbghelp", importc.}
proc SymSetOptions(options: uint32): uint32
proc SymInitialize(p: Handle; path: cstring; invade: Bool): Bool
proc SymRefreshModuleList(p: Handle): Bool
proc SymFunctionTableAccess64(p: Handle; address: uint64): pointer
proc SymGetModuleBase64(p: Handle; address: uint64): uint64
proc StackWalk64(machine: uint32; p, t: Handle; frame: var StackFrame64; regs: var Context;
                 read, functions, base, translate: pointer): Bool
{.pop.}

proc die*(msg: string) {.noreturn.} = quit "nifexec: " & msg

proc check(ok: Bool; what: string) =
  if ok == 0: die what & ": " & osErrorMsg(osLastError())

proc at(address: uint64): pointer {.inline.} =
  cast[pointer](address)                # cast: an address in the other process

type
  Child* = object
    ended*: bool
    exitCode*: int                   ## once it has ended
    process, firstHandle, job: Handle
    pid, first: uint32
    stopped: OrderedTable[uint32, Handle]   ## the suspended threads

proc readMem*(c: Child; vaddr: uint64; data: var openArray[byte]) =
  var got: csize_t = 0
  if data.len > 0 and ReadProcessMemory(c.process, at(vaddr), addr data[0], csize_t(data.len), got) == 0:
    die "cannot read the program at 0x" & toHex(vaddr) & ": " & osErrorMsg(osLastError())

proc region(c: Child; address: uint64): Region =
  result = default(Region)
  if VirtualQueryEx(c.process, at(address), result, csize_t(sizeof(Region))) == 0:
    die "the program has no memory at 0x" & toHex(address)

proc first(r: Region): uint64 {.inline.} = cast[uint64](r.BaseAddress)
proc last(r: Region): uint64 {.inline.} = cast[uint64](r.BaseAddress) + uint64(r.RegionSize)

proc isWritable(r: Region): bool =
  r.State == MEM_COMMIT and (r.Protect and PAGE_GUARD) == 0 and
    (r.Protect and (PAGE_READWRITE or PAGE_WRITECOPY or PAGE_EXECUTE_READWRITE or
                    PAGE_EXECUTE_WRITECOPY)) != 0

proc rawWrite(c: Child; vaddr: uint64; data: openArray[byte]) =
  var got: csize_t = 0
  check WriteProcessMemory(c.process, at(vaddr), unsafeAddr data[0], csize_t(data.len), got),
        "cannot write to the program at 0x" & toHex(vaddr)

proc writeMem*(c: Child; vaddr: uint64; data: openArray[byte]) =
  if data.len == 0: return
  const Area = WinLiveArea
  if vaddr >= Area.textBase and vaddr < Area.textBase + Area.textSize:
    # Reserved only: a page gets memory once there is code for it.
    if VirtualAllocEx(c.process, at(vaddr), csize_t(data.len), MEM_COMMIT, PAGE_EXECUTE_READ) == nil:
      die "no memory for the new code: " & osErrorMsg(osLastError())
  let r = region(c, vaddr)
  if isWritable(r): rawWrite(c, vaddr, data)
  else:
    var old, ignored = 0'u32
    check VirtualProtectEx(c.process, at(vaddr), csize_t(data.len), PAGE_READWRITE, old), "VirtualProtectEx"
    rawWrite c, vaddr, data
    check VirtualProtectEx(c.process, at(vaddr), csize_t(data.len), old, ignored), "VirtualProtectEx"
    discard FlushInstructionCache(c.process, at(vaddr), csize_t(data.len))

proc start*(exe: string; args: seq[string]; ignoreInterrupt = false): Child =
  ## `ignoreInterrupt`: Ctrl-C in the console is not for the program.
  result = Child()
  result.job = CreateJobObjectW(nil, nil)
  var limits = default(JobLimits)
  # What the program starts itself is not ours to end.
  limits.BasicLimitInformation.LimitFlags = JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE or
                                            JOB_OBJECT_LIMIT_SILENT_BREAKAWAY_OK
  check SetInformationJobObject(result.job, JobObjectExtendedLimitInformation, addr limits,
                                uint32(sizeof(limits))), "SetInformationJobObject"
  var si = default(StartupInfo)
  si.cb = uint32(sizeof(si))
  si.dwFlags = STARTF_USESTDHANDLES
  si.hStdInput = GetStdHandle(-10)
  si.hStdOutput = GetStdHandle(-11)
  si.hStdError = GetStdHandle(-12)
  for h in [si.hStdInput, si.hStdOutput, si.hStdError]:
    discard SetHandleInformation(h, HANDLE_FLAG_INHERIT, HANDLE_FLAG_INHERIT)
  var pi = default(ProcessInfo)
  let flags = CREATE_SUSPENDED or (if ignoreInterrupt: CREATE_NEW_PROCESS_GROUP else: 0'u32)
  check CreateProcessW(newWideCString(exe), newWideCString(quoteShellCommand(@[exe] & args)), nil, nil,
                       1, flags, nil, nil, si, pi), "starting " & exe
  result.process = pi.hProcess
  result.firstHandle = pi.hThread
  result.pid = pi.dwProcessId
  result.first = pi.dwThreadId
  if AssignProcessToJobObject(result.job, result.process) == 0:
    let why = osErrorMsg(osLastError())
    discard TerminateProcess(result.process, 1)
    die "AssignProcessToJobObject: " & why
  const Area = WinLiveArea
  if VirtualAllocEx(result.process, at(Area.textBase), csize_t(Area.textSize), MEM_RESERVE,
                    PAGE_EXECUTE_READ) != at(Area.textBase) or
     VirtualAllocEx(result.process, at(Area.dataBase), csize_t(Area.dataSize), MEM_RESERVE or MEM_COMMIT,
                    PAGE_READWRITE) != at(Area.dataBase):
    die "the program could not reserve memory: " & osErrorMsg(osLastError())
  discard ResumeThread(result.firstHandle)

proc serve*(c: var Child): bool =
  ## Deal with one thing that happened to the program, if there is any. Only its end is
  ## of interest here.
  result = false
  if not c.ended and WaitForSingleObject(c.process, 0) == 0:
    var code = 0'u32
    discard GetExitCodeProcess(c.process, code)
    if code >= 0xC000_0000'u32 and code < 0xD000_0000'u32:
      stderr.writeLine "nifexec: the program was ended by exception 0x" & toHex(code)
    c.ended = true
    c.exitCode = int(code)
    result = true

proc getContext(t: Handle; flags: uint32; regs: var Context): bool =
  regs = default(Context)
  regs.ContextFlags = flags
  result = GetThreadContext(t, regs) != 0

proc stopAll*(c: var Child) =
  ## Until no thread is left that runs: one that does can start another one.
  c.stopped.clear
  var found = true
  while found:
    found = false
    var last: Handle = nil             # open, as the next one is found by way of it
    while true:
      var t: Handle = nil
      if NtGetNextThread(c.process, last, ThreadRights, 0, 0, t) != 0: break
      if last != nil and c.stopped.getOrDefault(GetThreadId(last)) != last: discard CloseHandle(last)
      last = t
      let id = GetThreadId(t)
      if id in c.stopped: discard
      else:
        # `SuspendThread` only asks for it; the thread has stopped once it has a context.
        var regs = default(Context)
        if SuspendThread(t) != high(uint32) and getContext(t, CONTEXT_CONTROL, regs):
          c.stopped[id] = t
          found = true
    if last != nil and c.stopped.getOrDefault(GetThreadId(last)) != last: discard CloseHandle(last)
  discard serve(c)

proc resumeAll*(c: var Child) =
  for t in values(c.stopped):
    discard ResumeThread(t)
    discard CloseHandle(t)
  c.stopped.clear

proc context(t: Handle): Context =
  result = default(Context)
  if not getContext(t, CONTEXT_CONTROL_INTEGER, result):
    die "GetThreadContext: " & osErrorMsg(osLastError())

proc stackWords(c: Child; sp: uint64): seq[uint64] =
  ## What is in use of a stack is one region, as it is committed in one piece.
  let r = region(c, sp)
  result = newSeq[uint64](int(r.last - sp) div 8)
  var got: csize_t = 0
  if result.len > 0:
    check ReadProcessMemory(c.process, at(sp), addr result[0], csize_t(result.len * 8), got),
          "cannot read a stack of the program"

proc stacks*(c: Child): seq[StoppedStack] =
  ## Of the stopped threads.
  result = @[]
  for t in values(c.stopped):
    let regs = context(t)
    result.add StoppedStack(pc: regs.Rip, words: stackWords(c, regs.Rsp))

type
  FirstThread* = object
    pc*, sp*: uint64
    link*: uint64             ## where a call returns to that is not on the stack; 0 here
    stack*: seq[uint64]

var hasFunctionTables = false

proc returnSlot(c: Child): uint64 =
  ## Where the stack of the first thread has the address at which the code of a system
  ## library, if it is in any, returns to the program. 0: there is none, or not known.
  result = 0
  if not hasFunctionTables:
    hasFunctionTables = true
    discard SymSetOptions(4)                       # load nothing before it is needed
    discard SymInitialize(c.process, ".", 0)       # no search for symbols, we need none
  discard SymRefreshModuleList(c.process)
  var regs = default(Context)
  if not getContext(c.firstHandle, CONTEXT_FULL, regs): return
  const
    Amd64 = 0x8664'u32
    Flat = 3.cint
  var f = default(StackFrame64)
  f.AddrPC = Address64(Offset: regs.Rip, Mode: Flat)
  f.AddrStack = Address64(Offset: regs.Rsp, Mode: Flat)
  f.AddrFrame = Address64(Offset: regs.Rbp, Mode: Flat)
  for i in 0 ..< 100:
    if StackWalk64(Amd64, c.process, c.firstHandle, f, regs, nil, cast[pointer](SymFunctionTableAccess64),
                   cast[pointer](SymGetModuleBase64), nil) == 0: return
    let pc = f.AddrPC.Offset
    if pc >= WinLiveImage and pc < WinLiveArea.textBase + WinLiveArea.textSize:
      if i > 0: result = f.AddrStack.Offset - 8    # the call has pushed it
      return

proc firstThread*(c: Child): FirstThread =
  ## Of a stopped program. All 0 if the thread has ended. So is what the stack has of system
  ## libraries: there are old addresses among it that cannot be told from those in use.
  result = FirstThread()
  if not c.stopped.hasKey(c.first): return
  let regs = context(c.firstHandle)
  result.pc = regs.Rip
  result.sp = regs.Rsp
  result.stack = stackWords(c, regs.Rsp)
  let slot = returnSlot(c)
  if slot >= result.sp:
    for i in 0 ..< min(result.stack.len, int(slot - result.sp) div 8): result.stack[i] = 0

proc callBefore*(c: Child; address: uint64): tuple[isCall: bool, target: uint64] =
  ## Can a call return to `address`? `target` is 0 if only the running program knew it.
  var b = default(array[6, byte])
  readMem c, address - 6, b
  if b[1] == 0xE8'u8:
    let disp = uint32(b[2]) or (uint32(b[3]) shl 8) or (uint32(b[4]) shl 16) or (uint32(b[5]) shl 24)
    # the bits of a signed number
    result = (true, address + uint64(int64(cast[int32](disp))))
  else:
    # by a register, or by the slot of an extern
    result = ((b[4] == 0xFF'u8 and (b[5] and 0xF8'u8) == 0xD0'u8) or
              (b[0] == 0xFF'u8 and b[1] == 0x15'u8), 0'u64)

proc goOnAt*(c: Child; pc, sp: uint64) =
  ## The first thread calls the proc at `pc`, which must not return.
  var regs = default(Context)
  check Bool(getContext(c.firstHandle, CONTEXT_CONTROL, regs)), "GetThreadContext"
  regs.Rip = pc
  regs.Rsp = sp - 8                                # as after a call
  check SetThreadContext(c.firstHandle, regs), "SetThreadContext"

proc kill*(c: Child) = discard TerminateProcess(c.process, 1)

proc redirect*(c: Child; jumps: openArray[(uint64, uint64)]) =
  ## Turn the nop at each old entry into a jump to the new one.
  # There are thousands, in few regions.
  var opened: seq[(uint64, uint64, uint32)] = @[]
  for (old, new) in jumps:
    let disp = int64(new) - int64(old + uint64(LiveEntryNop.len))
    var jmp = [0xE9'u8, 0, 0, 0, 0]
    for i in 0 ..< 4: jmp[i + 1] = byte((disp shr (8 * i)) and 0xFF)
    for address in [old, old + uint64(jmp.len) - 1]:
      var isOpen = false
      for (first, last, _) in opened:
        if address >= first and address < last: isOpen = true
      if not isOpen:
        let r = region(c, address)
        var was = 0'u32
        check VirtualProtectEx(c.process, r.BaseAddress, r.RegionSize, PAGE_READWRITE, was), "VirtualProtectEx"
        opened.add (r.first, r.last, was)
    rawWrite c, old, jmp
  for (first, last, was) in opened:
    var ignored = 0'u32
    check VirtualProtectEx(c.process, at(first), csize_t(last - first), was, ignored), "VirtualProtectEx"
    discard FlushInstructionCache(c.process, at(first), csize_t(last - first))

proc workDir*(c: Child): string =
  ## Where the program looks for a file with a relative path; empty if it is about to end.
  const
    Parameters = 0x20'u64     # of the PEB
    CurrentDir = 0x38'u64     # of these parameters: a UNICODE_STRING
  result = ""
  var basics = default(ProcessBasics)
  if NtQueryInformationProcess(c.process, 0, addr basics, uint32(sizeof(basics)), nil) != 0: return
  var params = 0'u64
  var got: csize_t = 0
  if ReadProcessMemory(c.process, at(cast[uint64](basics.PebBaseAddress) + Parameters), addr params, 8, got) == 0:
    return
  var str = default(array[2, uint64])              # the length in bytes, the address
  if ReadProcessMemory(c.process, at(params + CurrentDir), addr str[0], 16, got) == 0: return
  let bytes = int(str[0] and 0xFFFF)
  var buf = newSeq[Utf16Char](bytes div 2 + 1)
  if ReadProcessMemory(c.process, at(str[1]), addr buf[0], csize_t(bytes), got) == 0: return
  result = $cast[WideCString](addr buf[0])

proc moduleBase(c: Child; name: string): uint64 =
  ## Where the program has a library; 0 if it has not loaded it.
  result = 0
  var s = CreateToolhelp32Snapshot(TH32CS_SNAPMODULE, c.pid)
  while s == InvalidHandle and int(osLastError()) == ERROR_BAD_LENGTH:    # it is loading one
    s = CreateToolhelp32Snapshot(TH32CS_SNAPMODULE, c.pid)
  if s == InvalidHandle: return
  var e = default(ModuleEntry)
  e.dwSize = uint32(sizeof(e))
  var more = Module32FirstW(s, e) != 0
  while more and result == 0:
    if cmpIgnoreCase($cast[WideCString](addr e.szModule[0]), name) == 0: result = cast[uint64](e.modBaseAddr)
    more = Module32NextW(s, e) != 0
  discard CloseHandle(s)

proc exporter(name: string; module: var Handle): uint64 =
  ## The address of `library!proc` in this process, and the library it is really in: one
  ## can hand on a proc of another.
  let bang = name.find('!')
  result = 0
  module = nil
  if bang <= 0: return
  let lib = LoadLibraryW(newWideCString(name.substr(0, bang - 1)))
  if lib == nil: return
  let p = GetProcAddress(lib, cstring(name.substr(bang + 1)))
  const FromAddress = 4'u32 or 2'u32               # without one more reference
  if p != nil and GetModuleHandleExW(FromAddress, p, module) != 0: result = cast[uint64](p)

proc fileOf(module: Handle): string =
  var buf = newSeq[Utf16Char](32768)
  discard GetModuleFileNameW(module, addr buf[0], uint32(buf.len))
  result = $cast[WideCString](addr buf[0])

proc loadLibraries*(c: Child; names: openArray[string]) =
  ## Has the program load the libraries of these `library!proc` that it does not have. It
  ## must be running: another thread may be in the loader. If that fails, `bindImport` will.
  for name in names:
    var module: Handle = nil
    if exporter(name, module) == 0: continue
    let path = fileOf(module)
    if moduleBase(c, path.extractFilename) != 0: continue
    let wide = newWideCString(path)
    let size = csize_t((wide.len + 1) * 2)
    let there = VirtualAllocEx(c.process, nil, size, MEM_RESERVE or MEM_COMMIT, PAGE_READWRITE)
    if there == nil: continue
    var got: csize_t = 0
    if WriteProcessMemory(c.process, there, addr wide[0], size, got) != 0:
      # kernel32 is at the same address in every process.
      let t = CreateRemoteThread(c.process, nil, 0,
                                 GetProcAddress(GetModuleHandleW(newWideCString("kernel32.dll")), "LoadLibraryW"),
                                 there, 0, nil)
      if t != nil:
        discard WaitForSingleObject(t, 10_000)
        discard CloseHandle(t)
    discard VirtualFreeEx(c.process, there, 0, MEM_RELEASE)

proc bindImport*(c: Child; slot: uint64; name: string; known: uint64): bool =
  ## Fill the slot of an extern. The program has the address already if it was linked
  ## with `name`. Otherwise ours tells it: the library is the same file in both, only it
  ## can be at another place.
  var bytes = default(array[8, byte])
  if known != 0: readMem c, known, bytes
  else:
    var module: Handle = nil
    let ours = exporter(name, module)
    if ours == 0: return false
    let there = moduleBase(c, fileOf(module).extractFilename)
    if there == 0: return false
    let value = ours - cast[uint64](module) + there
    for i in 0 ..< 8: bytes[i] = byte((value shr (8 * i)) and 0xFF)
  writeMem c, slot, bytes
  result = true
