#
#           nifexec — running programs on macOS arm64
#        (c) Copyright 2026 Andreas Rumpf
#
#    See the file "license.txt", included in this distribution.
#

## The counterpart of `child_linux`: the same procs, built on Mach.
##
## Whoever holds the port of a task may read, write, suspend and inspect it. For a
## program one starts oneself this needs no privilege and no signature: a traced
## process reports the signal of its own `exec` as a Mach exception, and that
## message carries its port. So the program is traced for its first moment only,
## which also tells the kernel that its code is going to change; after that it is
## an ordinary child, with its signals and its exit code to itself.

when defined(nimony):
  {.feature: "lenientnils".}
  {.feature: "assumeSync".}  # `programPid`: there is one thread

import std / [os, posix, strutils, syncio, dynlib, exitprocs]
import hostcalls
import "../nifasm/core" / livestate
import "../nifasm/image" / framewalk

# Nothing here comes from a C header, so that the native backend compiles it, too.
# `livetester` compares the layouts with the headers.

const
  PtTraceMe = 0.cint
  PtDetach = 11.cint
  PtSigExc = 12.cint
  PtThUpdate = 13.cint
  SpawnSetExec = 0x0040.cshort
  SpawnDisableAslr = 0x0100.cshort
  VmFlagsFixed = 0.cint
  VmProtRead = 1.cint
  VmProtWrite = 2.cint
  VmProtExecute = 4.cint
  VmProtCopy = 0x10.cint
  VmRegionBasicInfo64 = 9.cint
  VmRegionExtendedInfo = 13.cint
  PagePresent = 1.cint
  PagePagedOut = 0x10.cint
  ExcMaskSoftware = 1'u32 shl 5
  ExceptionDefault = 1.cint
  ArmThreadState64 = 6.cint
  ArmNeonState64 = 17.cint
  KernInvalidArgument = 4.cint
  KernTerminated = 37.cint
  MigServerDied = -308.cint
  MachSendInvalidDest = 0x10000003.cint
  MachSendMsg = 1.cint
  MachRcvMsg = 2.cint
  MachRcvTimeout = 0x100.cint
  RightReceive = 1.cuint
  TypeMakeSend = 20.cuint
  MattrCache = 1.cuint
  MachTaskBasicInfo = 20.cint
  CacheFlush = 6.cint         ## `MATTR_VAL_CACHE_FLUSH`
  PageSize = MacLiveArea.page

type
  Port = cuint
  Kern = cint                 ## `kern_return_t`
  MsgHeader = object          ## `mach_msg_header_t`
    msgh_bits, msgh_size, msgh_remote_port, msgh_local_port, msgh_voucher_port: cuint
    msgh_id: cint
  MsgBody = object            ## `mach_msg_body_t`
    msgh_descriptor_count: cuint
  PortDescriptor = object     ## `mach_msg_port_descriptor_t`
    name, pad, kind: cuint
  NdrRecord = array[8, byte]  ## `NDR_record_t`
  ExcRequest = object
    ## `exception_raise`
    head: MsgHeader
    body: MsgBody
    thread, task: PortDescriptor
    rest: array[256, cuint]
  ExcReply = object
    head: MsgHeader
    ndr: NdrRecord
    ret: Kern
  TaskInfo = object           ## `mach_task_basic_info_data_t`
    virtual_size, resident_size, resident_size_max: uint64
    user_time, system_time: array[2, cint]
    policy, suspend_count: cint
  ThreadState = array[68, cuint]
    ## `arm_thread_state64_t`: x0 .. x28, fp, lr, sp, pc as pairs of words, cpsr.
  NeonState = array[132, cuint]
    ## `arm_neon_state64_t`: v0 .. v31 as four words each, fpsr, fpcr, padding.

type
  VnodeInfoPath = object      ## `struct vnode_info_path`
    vip_vi: array[19, uint64]
    vip_path: array[1024, char]
  VnodePathInfo = object      ## `struct proc_vnodepathinfo`
    pvi_cdir, pvi_rdir: VnodeInfoPath

const NdrLittleEndian: NdrRecord = [0'u8, 0, 0, 0, 1, 0, 0, 0] ## `NDR_record`

proc machTaskSelf(): Port {.importc: "mach_task_self".}
proc mach_port_allocate(task: Port; right: cuint; name: var Port): Kern {.importc.}
proc mach_port_insert_right(task, name, right: Port; kind: cuint): Kern {.importc.}
when defined(nimony):
  {.pragma: machMsg, importc.}
else:
  # The modules of Nim include this header, and there the message has another type.
  {.pragma: machMsg, importc, header: "<mach/message.h>".}
proc mach_msg(msg: pointer; option: cint; sendSize, rcvSize: cuint; rcvName: Port;
              timeout: cuint; notify: Port): Kern {.machMsg.}
proc task_swap_exception_ports(task: Port; mask: cuint; port: Port; behavior, flavor: cint;
                               masks: ptr cuint; count: var cuint; ports: ptr Port;
                               behaviors, flavors: ptr cint): Kern {.importc.}
proc task_set_exception_ports(task: Port; mask: cuint; port: Port;
                              behavior, flavor: cint): Kern {.importc.}
proc task_suspend(task: Port): Kern {.importc.}
proc task_resume(task: Port): Kern {.importc.}
proc task_info(task: Port; flavor: cint; info: ptr TaskInfo; count: var cuint): Kern {.importc.}
proc task_threads(task: Port; list: var ptr UncheckedArray[Port]; count: var cuint): Kern {.
  importc.}
proc thread_get_state(thread: Port; flavor: cint; state: ptr cuint; count: var cuint): Kern {.
  importc.}
proc mach_port_deallocate(task, name: Port): Kern {.importc.}
proc vm_machine_attribute(task: Port; address, size: culong; attribute: cuint;
                          value: var cint): Kern {.importc.}
proc mach_error_string(e: Kern): cstring {.importc.}
proc mach_vm_allocate(task: Port; address: var uint64; size: uint64; flags: cint): Kern {.importc.}
proc mach_vm_protect(task: Port; address, size: uint64; setMaximum, protection: cint): Kern {.importc.}
proc mach_vm_write(task: Port; address: uint64; data: pointer; count: cuint): Kern {.importc.}
proc mach_vm_read_overwrite(task: Port; address, size: uint64; data: pointer;
                            got: var uint64): Kern {.importc.}
proc mach_vm_region(task: Port; address, size: var uint64; flavor: cint; info: ptr cint;
                    count: var cuint; objectName: var Port): Kern {.importc.}
proc mach_vm_page_range_query(task: Port; address, size: uint64; dispositions: ptr cint;
                              count: var uint64): Kern {.importc.}
proc ptrace(req: cint; pid: Pid; address: int; data: cint): cint {.importc.}
proc proc_pidinfo(pid, flavor: cint; arg: uint64; buffer: pointer; size: cint): cint {.
  importc.}
proc nsGetEnviron(): ptr ExecArgs {.importc: "_NSGetEnviron".}

proc die*(msg: string) {.noreturn.} = quit "nifexec: " & msg

proc check(r: Kern; what: string) =
  if r != 0: die what & ": " & $mach_error_string(r)

type
  Child* = object
    ended*: bool
    exitCode*: int            ## once it has ended
    pid: Pid
    task: Port
    helper*: Pid              ## the build command, while there is one
    helperExit*: int

var programPid: Pid = 0       ## for the exits below; 0 once it has ended

proc endProgram() {.noconv.} =
  ## The program must not outlive its runner.
  if programPid > 0: discard kill(programPid, SIGKILL)

proc onSignal(sig: cint) {.noconv.} =
  endProgram()
  exitnow 128 + sig

proc protect(c: Child; first, last: uint64; prot: cint) =
  check mach_vm_protect(c.task, first, last - first, 0, prot), "mach_vm_protect"

proc makeExecutable(c: Child; first, last: uint64) =
  protect c, first, last, VmProtRead or VmProtExecute
  var flush = CacheFlush
  check vm_machine_attribute(c.task, culong(first), culong(last - first), MattrCache, flush),
        "flushing the instruction cache"

proc writeRaw(c: Child; vaddr: uint64; data: openArray[byte]) =
  if data.len > 0:
    check mach_vm_write(c.task, vaddr, addr data[0], cuint(data.len)),
          "cannot write to the program at 0x" & toHex(vaddr)

proc writeMem*(c: Child; vaddr: uint64; data: openArray[byte]) =
  ## New code or data. A new generation's code has pages of its own.
  writeRaw c, vaddr, data
  if vaddr >= MacLiveArea.textBase and vaddr < MacLiveArea.dataBase:
    makeExecutable c, vaddr and not (PageSize - 1),
                   (vaddr + uint64(data.len) + PageSize - 1) and not (PageSize - 1)

proc readMem*(c: Child; vaddr: uint64; data: var openArray[byte]) =
  var got = 0'u64
  check mach_vm_read_overwrite(c.task, vaddr, uint64(data.len), addr data[0], got),
        "cannot read the program at 0x" & toHex(vaddr)

proc receive(port: Port; request: var ExcRequest) =
  request = default(ExcRequest)
  check mach_msg(addr request.head, MachRcvMsg or MachRcvTimeout, 0, cuint(sizeof(request)), port,
                 10_000, 0), "the program did not start"

proc reply(request: ExcRequest) =
  var answer = default(ExcReply)
  answer.head.msgh_bits = request.head.msgh_bits and 0x1F
  answer.head.msgh_size = cuint(sizeof(answer))
  answer.head.msgh_remote_port = request.head.msgh_remote_port
  answer.head.msgh_id = request.head.msgh_id + 100
  answer.ndr = NdrLittleEndian
  check mach_msg(addr answer.head, MachSendMsg, cuint(sizeof(answer)), 0, 0, 0, 0), "mach_msg"

proc dropSignal(pid: Pid; request: ExcRequest) =
  ## The program shall not see the signal `request` reports.
  let r = pcall ptrace(PtThUpdate, pid, int(request.thread.name), 0)
  if r < 0: die "PT_THUPDATE: " & errorText(r)

proc isSuspended(task: Port): bool =
  var info = default(TaskInfo)
  var words = cuint(sizeof(info) div sizeof(cuint))
  check task_info(task, MachTaskBasicInfo, addr info, words), "task_info"
  result = info.suspend_count > 0

proc start*(exe: string; args: seq[string]): Child =
  let self = machTaskSelf()
  var port: Port = 0
  check mach_port_allocate(self, RightReceive, port), "mach_port_allocate"
  check mach_port_insert_right(self, port, port, TypeMakeSend), "mach_port_insert_right"
  # A child inherits the exception ports, so they are ours for the `fork` only.
  var
    masks {.noinit.}: array[32, cuint]
    ports {.noinit.}: array[32, Port]
    behaviors {.noinit.}, flavors {.noinit.}: array[32, cint]
    count = 32.cuint
  check task_swap_exception_ports(self, ExcMaskSoftware, port, ExceptionDefault, ArmThreadState64,
                                  addr masks[0], count, addr ports[0], addr behaviors[0],
                                  addr flavors[0]), "task_swap_exception_ports"
  var argv = initArgList(exe, args)
  var path = exe
  let env = nsGetEnviron()[]
  let pid = Pid(pcall fork())
  if pid < 0: die "fork: " & errorText(clong(pid))
  if pid == 0:
    if ptrace(PtTraceMe, 0, 0, 0) != -1 and ptrace(PtSigExc, 0, 0, 0) != -1:
      var attr = default(SpawnAttr)
      var ignored: Pid = 0
      discard posix_spawnattr_init(attr)
      discard posix_spawnattr_setflags(attr, SpawnSetExec or SpawnDisableAslr)
      when defined(nimony):
        discard posix_spawn(ignored, path.toCString, nil, addr attr, raw(argv), env)
      else:
        var actions = default(Tposix_spawn_file_actions)
        discard posix_spawn_file_actions_init(actions)
        discard posix_spawn(ignored, path.toCString, actions, attr, raw(argv), env)
    exitnow 127
  programPid = pid
  addExitProc endProgram
  for sig in [SIGINT, SIGTERM, SIGHUP]: signal(sig, onSignal)
  for i in 0 ..< int(count):
    check task_set_exception_ports(self, masks[i], ports[i], behaviors[i], flavors[i]),
          "task_set_exception_ports"

  # The `exec` itself. Nothing is mapped yet but the image, so the addresses are free.
  var request {.noinit.}: ExcRequest
  receive port, request
  result = Child(pid: pid, task: request.task.name)
  for (base, size) in [(MacLiveArea.textBase, MacLiveArea.textSize),
                       (MacLiveArea.dataBase, MacLiveArea.dataSize)]:
    var at = base
    check mach_vm_allocate(result.task, at, size, VmFlagsFixed),
          "the program could not reserve memory at 0x" & toHex(base)
  # One can only let go of a process that is stopped by a signal.
  check kill(pid, SIGSTOP), "SIGSTOP"
  dropSignal pid, request
  reply request
  receive port, request
  let detached = pcall ptrace(PtDetach, pid, 1, 0)
  if detached < 0: die "PT_DETACH: " & errorText(detached)
  check task_set_exception_ports(result.task, ExcMaskSoftware, 0, ExceptionDefault,
                                 ArmThreadState64), "task_set_exception_ports"
  reply request
  # Now the signal takes effect. A SIGCONT that is sent before is lost, and `waitpid`
  # tells about the stop a moment before the kernel suspends the task.
  var status: cint = 0
  if waitpid(pid, status, WUNTRACED) != pid or not WIFSTOPPED(status):
    die "the program did not start"
  while not isSuspended(result.task): sleep 1
  check kill(pid, SIGCONT), "SIGCONT"

proc serve*(c: var Child): bool =
  ## Note that the program or the helper has ended, if one has.
  var status: cint = 0
  let pid = Pid(pcall waitpid(Pid(-1), status, WNOHANG))
  if pid < 0: die "waitpid: " & errorText(clong(pid))
  if pid == 0: return false
  result = true
  let code = if WIFEXITED(status): int(WEXITSTATUS(status)) else: 128 + int(WTERMSIG(status))
  if pid == c.helper:
    c.helper = 0
    c.helperExit = code
  elif pid == c.pid:
    programPid = 0
    if WIFSIGNALED(status):
      stderr.writeLine "nifexec: the program was killed by signal " & $WTERMSIG(status)
    c.ended = true
    c.exitCode = code

proc stopAll*(c: var Child) =
  if task_suspend(c.task) != 0:
    # Only a program that is gone cannot be suspended.
    while not c.ended:
      if not serve(c): sleep 1

proc resumeAll*(c: var Child) = check task_resume(c.task), "task_resume"

proc getState(thread: Port; flavor: cint; state: var openArray[cuint]): bool =
  ## Of a stopped thread. One that was about to end when the program was stopped is
  ## listed, but can be gone by the time it is asked. It runs none of the program's code
  ## any more, so it is left out: false. The answer tells how far its end has got: it is
  ## marked as terminated, its port stands for no thread, the port died before the answer,
  ## or the port is dead.
  var words = cuint(state.len)
  let r = thread_get_state(thread, flavor, addr state[0], words)
  result = r notin [KernTerminated, KernInvalidArgument, MigServerDied, MachSendInvalidDest]
  if result: check r, "thread_get_state"

iterator threadStates(c: Child): (ThreadState, NeonState) {.sideEffect.} =
  ## Of the stopped threads: the general purpose and the vector registers.
  var threads: ptr UncheckedArray[Port] = nil
  var count: cuint = 0
  check task_threads(c.task, threads, count), "task_threads"
  for t in 0 ..< int(count):
    var state = default(ThreadState)
    var vectors = default(NeonState)
    let there = getState(threads[t], ArmThreadState64, state) and getState(threads[t], ArmNeonState64, vectors)
    check mach_port_deallocate(machTaskSelf(), threads[t]), "mach_port_deallocate"
    if there: yield (state, vectors)

proc stacks*(c: Child): seq[StoppedStack] =
  ## Of the stopped threads.
  result = @[]
  for state, _ in threadStates(c):
    template reg(i: int): uint64 = uint64(state[2*i]) or (uint64(state[2*i + 1]) shl 32)
    var s = StoppedStack(pc: reg(32), link: reg(30))
    let sp = reg(31)
    var first = sp
    var size = 0'u64
    var info {.noinit.}: array[16, cint]
    var infoLen = 9.cuint
    var obj: Port = 0
    check mach_vm_region(c.task, first, size, VmRegionBasicInfo64, addr info[0], infoLen, obj),
          "mach_vm_region"
    if first <= sp and sp < first + size:
      var stack = newSeq[byte](int(first + size - sp))
      readMem c, sp, stack
      for i in countup(0, stack.len - 8, 8):
        var w = 0'u64
        for k in 0 ..< 8: w = w or (uint64(stack[i + k]) shl (8 * k))
        s.words.add w
    result.add s

proc registers*(c: Child): seq[uint64] =
  result = @[]
  for state, vectors in threadStates(c):
    for i in 0 .. 29: result.add uint64(state[2*i]) or (uint64(state[2*i + 1]) shl 32)
    for i in 0 ..< 64: result.add uint64(vectors[2*i]) or (uint64(vectors[2*i + 1]) shl 32)

proc stackPointers(c: Child): seq[uint64] =
  result = @[]
  for state, _ in threadStates(c): result.add uint64(state[62]) or (uint64(state[63]) shl 32)

proc touched(c: Child; at: uint64; pages: int): seq[bool] =
  ## Which of the pages of an anonymous mapping were ever used; the others are zero.
  result = newSeq[bool](pages)
  var states = newSeq[cint](pages)
  var got = uint64(pages)
  let r = mach_vm_page_range_query(c.task, at, uint64(pages) * PageSize, addr states[0], got)
  for i in 0 ..< pages:
    # Without an answer a page counts as used.
    result[i] = r != 0 or uint64(i) >= got or (states[i] and (PagePresent or PagePagedOut)) != 0

iterator writableMemory*(c: Child; dataEnd: uint64): seq[uint64] {.sideEffect.} =
  ## All the program can write to, without what is reserved for later (from `dataEnd`
  ## on), what is below the end of a stack and what was never used. Nothing at all
  ## stands for a part that cannot be read.
  let stacks = stackPointers(c)
  var at = 0'u64
  while true:
    var size = 0'u64
    var info {.noinit.}: array[16, cint]
    var infoLen = 9.cuint
    var obj: Port = 0
    if mach_vm_region(c.task, at, size, VmRegionExtendedInfo, addr info[0], infoLen, obj) != 0: break
    let anonymous = ((info[7] shr 16) and 0xFF) == 0            # `external_pager`
    let regionEnd = at + size
    var last = regionEnd
    if at >= MacLiveArea.dataBase and at < MacLiveArea.dataBase + MacLiveArea.dataSize:
      last = min(last, dataEnd)
    let isCode = at >= MacLiveArea.textBase and at < MacLiveArea.textBase + MacLiveArea.textSize
    if (info[0] and VmProtWrite) != 0 and not isCode:
      for sp in stacks:
        if sp >= at and sp < last: at = sp and not 7'u64
      while at < last:
        # As much as one call can tell about, then the used runs in it.
        let stop = min(last, (at and not (PageSize - 1)) + 0x400_0000'u64)
        let firstPage = at div PageSize
        let pages = int((stop + PageSize - 1) div PageSize - firstPage)
        let used = if anonymous: touched(c, firstPage * PageSize, pages) else: newSeq[bool](0)
        while at < stop:
          var till = at
          while till < stop and till - at < 0x10_0000'u64 and
              (not anonymous or used[int(till div PageSize - firstPage)]):
            till = min(stop, (till and not (PageSize - 1)) + PageSize)
          if till == at: at = min(stop, (at and not (PageSize - 1)) + PageSize)
          else:
            var words = newSeq[uint64](int(till - at) div 8)
            var got = 0'u64
            if mach_vm_read_overwrite(c.task, at, uint64(words.len * 8), addr words[0], got) != 0:
              words.setLen 0
            yield words
            at = till
    at = regionEnd

proc instr(x: uint32): array[4, byte] =
  result = default(array[4, byte])
  for i in 0 ..< 4: result[i] = byte((x shr (8 * i)) and 0xFF)

proc redirect*(c: Child; jumps: openArray[(uint64, uint64)]) =
  ## Turn the nop at each old entry into a jump to the new one, through the room
  ## before the entry. The pages are not executable meanwhile, but nothing runs.
  var pages: seq[(uint64, uint64)] = @[]           # merged as far as neighbours go
  for (old, _) in jumps:
    let first = (old - uint64(LiveVeneerSize)) and not (PageSize - 1)
    let last = (old + 4 + PageSize - 1) and not (PageSize - 1)
    if pages.len > 0 and first >= pages[^1][0] and first <= pages[^1][1]:
      pages[^1][1] = max(pages[^1][1], last)
    else: pages.add (first, last)
  for (first, last) in pages:
    protect c, first, last, VmProtRead or VmProtWrite or VmProtCopy
  for (old, new) in jumps:
    let veneer = old - uint64(LiveVeneerSize)
    let distance = int64(new shr 12) - int64(veneer shr 12)
    var code = default(array[16, byte])
    let words = [0x90000010'u32 or (uint32(distance and 3) shl 29) or
                   (uint32((distance shr 2) and 0x7FFFF) shl 5),    # adrp x16, new@PAGE
                 0x91000210'u32 or (uint32(new and 0xFFF) shl 10),  # add x16, x16, new@PAGEOFF
                 0xD61F0200'u32,                                    # br x16
                 0x17FFFFFD'u32]                                    # the entry: b .-12
    for i, w in words:
      let b = instr(w)
      for k in 0 ..< 4: code[4*i + k] = b[k]
    writeRaw c, veneer, code
  for (first, last) in pages: makeExecutable c, first, last

proc workDir*(c: Child): string =
  ## Where the program looks for a file with a relative path; empty if it is about to end.
  const PidVnodePathInfo = 9.cint            # `PROC_PIDVNODEPATHINFO`
  var info {.noinit.}: VnodePathInfo
  result = ""
  if proc_pidinfo(cint(c.pid), PidVnodePathInfo, 0, addr info, cint(sizeof(info))) <= 0: return
  for ch in info.pvi_cdir.vip_path:
    if ch == '\0': break
    result.add ch

proc bindImport*(c: Child; slot: uint64; name: string; known: uint64): bool =
  ## Fill a GOT slot. The program has the address already if it was linked with
  ## `name`. Otherwise ours is the right one: the system libraries are at the same
  ## place in every process.
  var bytes = default(array[8, byte])
  if known != 0: readMem c, known, bytes
  else:
    var symbol = name.substr(1)                                 # without the `_`
    let address = symAddr(loadLib(), symbol.toCString)
    if address == nil: return false
    copyMem addr bytes[0], addr address, 8
  writeRaw c, slot, bytes
  result = true
