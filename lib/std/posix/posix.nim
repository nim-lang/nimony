## This is a raw POSIX interface module. It does not provide any
## convenience: cstrings are used instead of proper Nim strings and
## return codes indicate errors. If you want exceptions
## and a proper Nim-like interface, use the OS module or write a wrapper.
##
## Every binding is header-free: types and constants are ABI transcriptions
## (see linux/, macos/, freebsd/, and illumos/) and procs bind real libc/kernel symbols.
## `-d:useLibc` changes which allocator the stdlib uses, never which
## declarations exist.
## ABI declarations are checked by tests/nimony/stdlib/tposixabi.nim.

when defined(haiku):
  # On Haiku wait4 lives in libbsd
  {.passL: "-lbsd".}

# Workaround https://github.com/nim-lang/nimony/issues/985
when defined(posix):
  # Foundation types must precede platform Stat layouts: nimony does not
  # resolve forward references across these conditional type sections.
  type
    ClockId* = cint  ## clockid_t (int on Linux, Darwin and FreeBSD)
    Time* = distinct clong  ## time_t
    Timespec* {.pure.} = object
      tv_sec*: Time  ## Seconds.
      tv_nsec*: clong  ## Nanoseconds.
    IOVec* {.pure} = object ## struct iovec
      iov_base*: pointer ## Base address of a memory region for input or output.
      iov_len*: csize_t ## The size of the memory pointed to by iov_base.
    SockLen* = cuint ## socklen_t
    InAddr* {.pure.} = object ## struct in_addr
      s_addr*: uint32
    InAddrScalar* = uint32
    Sighandler* = proc (a: cint) {.noconv.}
    FileHandle* = cint
    SocketHandle* = cint
    Pid* = cint  ## pid_t
    Uid* = cuint  ## uid_t
    Gid* = cuint  ## gid_t
    PollFd* {.pure.} = object ## struct pollfd
      fd*: cint
      events*: cshort
      revents*: cshort

  # Private includes preserve the public namespace and type identity.
  # Order: foundations, OS constants/layouts, shared helpers, OS operations.
  when defined(linux):
    include "linux/consts"
    include "linux/types"
  elif defined(osx):
    include "macos/consts"
    include "macos/types"
  elif defined(freebsd):
    include "freebsd/consts"
    include "freebsd/types"
  elif defined(illumos):
    when defined(nimNoLibc):
      {.error: "illumos always requires libc; nimNoLibc is not supported".}
    include "illumos/consts"
    include "illumos/types"
  else:
    {.error: "std/posix has no transcribed ABI for this OS; supported: Linux, macOS, FreeBSD (amd64/arm64), illumos/amd64".}

  # Permission bits shared by the supported ABIs.
  const
    S_IRUSR* = cint(0o400)
    S_IWUSR* = cint(0o200)

  # Shared by the supported ABIs, too.
  const
    SIGHUP* = cint(1)
    SIGINT* = cint(2)
    PROT_EXEC* = cint(4)

  const linuxA64Raw* = defined(linux) and defined(arm64) and defined(nimNoLibc)
    ## Linux/AArch64 on the truly freestanding backend (`nimony n`: arkham +
    ## nifasm, no libc linked). The asm-generic syscall table lacks legacy
    ## operations such as open/stat/fork; linux/arm64/raw implements them
    ## using the available *at/*2/clone calls.
    ##
    ## `nimNoLibc`: the C backend still links libc, so there open/stat are
    ## real symbols. Raw bindings there would emit newfstatat calls, which
    ## glibc does not export under that name.

  const freebsdRaw* = defined(freebsd) and defined(nimNoLibc)
    ## FreeBSD freestanding bindings use raw syscalls; nifasm normalizes
    ## their carry-flag errors to -errno. Legacy libc operations are rebuilt
    ## in freebsd/bindings and freebsd/dirs over the available traps.

  const rawSyscalls* = defined(nimNoLibc) and (defined(linux) or defined(freebsd))
    ## Darwin still links libSystem even on the freestanding backend.

  const StatHasNanoseconds* = true
    ## All supported targets store nanosecond-resolution timestamps.

  template st_mtime*(s: Stat): int64 = int64(s.st_mtim.tv_sec)
    ## Time of last data modification (seconds since epoch).

  # GCC treats POSIX functions like execve as builtins and diagnoses pointer
  # qualifier differences in our header-free bindings despite identical ABI
  # (nim-lang/nimony#2148). Clang has no such warning, so guard this to GCC.
  # On macOS, iOS and Android the default `gcc` command is commonly a clang
  # alias; clang rejects the GCC-only flag with `-Wunknown-warning-option`.
  when defined(gcc) and not (defined(osx) or defined(ios) or defined(android)):
    {.passC: "-Wno-builtin-declaration-mismatch".}

  proc fcntl*(a1: cint, a2: cint): cint {.varargs, importc: "fcntl", sideEffect.}
  proc close*(a1: cint): cint {.importc: "close".}

  # Header macros reimplemented from the file-type bits, identical across
  # the supported ABIs.
  template fileType(m: Mode): uint32 = uint32(m) and 0o170000'u32 # S_IFMT
  func S_ISBLK*(m: Mode): bool = fileType(m) == 0o060000'u32
  func S_ISCHR*(m: Mode): bool = fileType(m) == 0o020000'u32
  func S_ISDIR*(m: Mode): bool = fileType(m) == 0o040000'u32
  func S_ISFIFO*(m: Mode): bool = fileType(m) == 0o010000'u32
  func S_ISREG*(m: Mode): bool = fileType(m) == 0o100000'u32
  func S_ISLNK*(m: Mode): bool = fileType(m) == 0o120000'u32
  func S_ISSOCK*(m: Mode): bool = fileType(m) == 0o140000'u32

  # C size_t must not be declared as int when another binding includes
  # sys/mman.h in the same C unit.
  proc munmap*(a1: nil pointer, a2: csize_t): cint {.importc: "munmap".}

  # errno is libc's: a freestanding build has none, and every raw call returns
  # its error as -errno instead (`pcall`). The C backend still links libc, and
  # libc writes its own errno slot.
  when not rawSyscalls:
    when defined(osx):
      include "macos/errno"
    elif defined(linux):
      include "linux/errno"
    elif defined(freebsd):
      include "freebsd/errno"
    elif defined(illumos):
      include "illumos/errno"
    proc errno*(): cint {.inline.} = errnoLocation()[]
      ## The last error code (libc's errno).

  template pcall*(x: untyped): clong {.untyped.} =
    ## Normalize a syscall-style call: non-negative result or -errno.
    ## Freestanding calls already return -errno; libc returns -1 and sets
    ## its errno slot. Consumers should use this instead of reading errno.
    when rawSyscalls:
      clong(x)
    else:
      let r = clong(x)
      if r < 0: clong(-errno()) else: r

  template mmapFailed*(p: pointer): bool =
    ## Kernel errors are addresses in [-4095, -1]; libc's MAP_FAILED (-1)
    ## is in the same range.
    cast[int](p) >= -4095 and cast[int](p) <= -1

  template mmapErrno*(p: pointer): cint =
    ## Error code for a failed mmap.
    when rawSyscalls: cint(-cast[int](p))
    else: errno()

  proc clock_gettime*(a1: ClockId, a2: var Timespec): cint {.importc: "clock_gettime", sideEffect.}
  when not rawSyscalls:
    proc getcwd*(a1: cstring, a2: int): nil cstring {.importc: "getcwd", sideEffect.}
  proc chdir*(path: cstring): cint {.importc: "chdir", sideEffect.}
  proc realpath*(path, resolved: cstring): cstring {.importc: "realpath", sideEffect.}

  # Platform operations depend on the shared pcall/errno helpers above.
  # A single fixed-arity `open` with a defaulted `mode`. A `varargs` form would
  # be monomorphized by sem into separate 2- and 3-argument variants that both
  # `importc "open"` — and `nimony n` lowers each importc syscall to a single
  # register-signature stub keyed by the C name, so two different arities would
  # collapse to a single stub and the shorter call would leave a declared arg
  # unbound. With a default, `open(fc, flags)` and `open(fc, flags, mode)` are
  # the same 3-arg call (the kernel ignores `mode` unless O_CREAT is set).
  #
  # On i386 and 32-bit ARM every symbol that touches a 64-bit `Off` binds the LFS
  # variant (`open64`/`stat64`/...): the plain names there speak the legacy
  # 32-bit-off_t ABI, and our `Off` is int64 on every architecture.
  # Directory entry type constants shared by the supported ABIs.
  const
    DT_UNKNOWN* = 0'u8
    DT_FIFO* = 1'u8
    DT_CHR* = 2'u8
    DT_DIR* = 4'u8
    DT_BLK* = 6'u8
    DT_REG* = 8'u8
    DT_LNK* = 10'u8
    DT_SOCK* = 12'u8
    DT_WHT* = 14'u8

  when defined(linux):
    include "linux/bindings"
    include "linux/dirs"
  elif defined(osx):
    include "macos/bindings"
    include "macos/dirs"
  elif defined(freebsd):
    include "freebsd/bindings"
    include "freebsd/dirs"
  elif defined(illumos):
    include "illumos/bindings"
    include "illumos/dirs"

  when rawSyscalls and defined(linux):
    proc sysGetcwd(buf: cstring; size: int): clong {.importc: "getcwd", sideEffect.}
      ## The syscall, not libc's: the length of the path written, or -errno.

  proc tryGetcwd*(buf: cstring; size: int): clong {.sideEffect.} =
    ## Writes the current directory, NUL-terminated, into `buf`. Returns 0, or
    ## -errno (-ERANGE when `size` is too small).
    when rawSyscalls:
      let r = clong(sysGetcwd(buf, size))
      result = if r < 0: r else: 0
    else:
      result = if getcwd(buf, size) == nil: -clong(errno()) else: 0

  proc sysconf*(a1: cint): int {.importc: "sysconf".}

  when not defined(illumos):
    # sys/wait.h status macros, reimplemented natively.
    func WEXITSTATUS*(s: cint): cint = (s and 0xff00) shr 8
    func WTERMSIG*(s: cint): cint = s and 0x7f
    func WSTOPSIG*(s: cint): cint = WEXITSTATUS(s)
    func WIFEXITED*(s: cint): bool = WTERMSIG(s) == 0
    func WIFSTOPPED*(s: cint): bool = (s and 0xff) == 0x7f
    when defined(freebsd):
      # FreeBSD reports a continued child as SIGCONT, not a terminating signal.
      func WIFCONTINUED*(s: cint): bool = s == SIGCONT
      func WIFSIGNALED*(s: cint): bool =
        WTERMSIG(s) != 0x7f and WTERMSIG(s) != 0 and s != SIGCONT
    else:
      func WIFSIGNALED*(s: cint): bool = (cast[int8]((s and 0x7f) + 1) shr 1) > 0
      func WIFCONTINUED*(s: cint): bool = s == WCONTINUED

  # Use plain C char for execve's char** (cstring uses unsigned char*).
  type CChar* {.importc: "char", nodecl.} = int8
  type CCharArray* = nil ptr UncheckedArray[nil ptr CChar]

  when defined(illumos) or defined(osx):
    include "spawn"

  proc execve*(path: cstring; argv, env: CCharArray): cint {.importc: "execve", sideEffect.}
  when rawSyscalls:
    let mainEnviron {.importc: "nimEnviron".}: CCharArray
    proc execv*(path: cstring; argv: CCharArray): cint {.sideEffect.} =
      ## The kernel has only `execve`; it is libc that passes the environment on.
      execve(path, argv, mainEnviron)
  else:
    proc execv*(path: cstring; argv: CCharArray): cint {.importc: "execv", sideEffect.}
  # waitpid is libc sugar for wait4 with NULL rusage. wait4 is exported by
  # glibc, musl and libSystem, and arkham lowers it to the raw syscall.
  when not defined(illumos):
    proc wait4(pid: Pid; status: var cint; options: cint;
               rusage: nil pointer): Pid {.importc: "wait4", sideEffect.}
    proc waitpid*(pid: Pid; status: var cint; options: cint): Pid {.inline.} =
      wait4(pid, status, options, nil)
  proc kill*(pid: Pid; sig: cint): cint {.importc: "kill", sideEffect.}
  when not rawSyscalls:
    proc signal*(sig: cint; handler: Sighandler) {.importc: "signal", sideEffect.}
      ## Freestanding builds have none: the kernel returns from a handler by way
      ## of a trampoline that libc provides.
  proc getpid*(): Pid {.importc: "getpid", sideEffect.}
  proc setpgid*(pid, pgid: Pid): cint {.importc: "setpgid", sideEffect.}
  proc getuid*(): Uid {.importc: "getuid", sideEffect.}
  proc geteuid*(): Uid {.importc: "geteuid", sideEffect.}
  const
    F_OK* = cint(0)
    R_OK* = cint(4)
    W_OK* = cint(2)
    X_OK* = cint(1)
  when not linuxA64Raw:
    proc access*(path: cstring; mode: cint): cint {.importc: "access", sideEffect.}
  # On linuxA64Raw, `access` is the `faccessat` wrapper in linux/arm64/raw.
  proc getgid*(): Gid {.importc: "getgid", sideEffect.}
  proc getegid*(): Gid {.importc: "getegid", sideEffect.}
  const
    LOCK_SH* = cint(1)
    LOCK_EX* = cint(2)
    LOCK_NB* = cint(4)
    LOCK_UN* = cint(8)
  proc flock*(fd: cint; operation: cint): cint {.importc: "flock", sideEffect.}
  proc getsockopt*(a1: SocketHandle; a2, a3: cint; a4: pointer;
                   a5: ptr SockLen): cint {.importc: "getsockopt", sideEffect.}
  proc setsockopt*(a1: SocketHandle; a2, a3: cint; a4: pointer;
                   a5: SockLen): cint {.importc: "setsockopt", sideEffect.}
  const
    POLLIN* = cshort(0x0001)
    POLLPRI* = cshort(0x0002)
    POLLOUT* = cshort(0x0004)
    POLLERR* = cshort(0x0008)
    POLLHUP* = cshort(0x0010)
    POLLNVAL* = cshort(0x0020)
  when not linuxA64Raw:
    proc poll*(fds: ptr PollFd; nfds: cuint; timeout: cint): cint {.
      importc: "poll", sideEffect.}
  # On linuxA64Raw, `poll` is the `ppoll` wrapper in linux/arm64/raw.
  proc exitnow*(status: cint) {.importc: "_exit", noreturn.}
  proc read*(fildes: cint; buf: pointer; nbyte: int): int {.importc: "read", sideEffect.}
  proc write*(fildes: cint; buf: pointer; nbyte: int): int {.importc: "write", sideEffect.}
  const
    PreadName = when defined(linux) and (defined(i386) or defined(arm)): "pread64" else: "pread"
    PwriteName = when defined(linux) and (defined(i386) or defined(arm)): "pwrite64" else: "pwrite"
  proc pread*(fildes: cint; buf: pointer; nbyte: int; offset: Off): int {.importc: PreadName, sideEffect.}
  proc pwrite*(fildes: cint; buf: pointer; nbyte: int; offset: Off): int {.importc: PwriteName, sideEffect.}

  # genMainProc captures main's envp into nimEnviron on every backend.
  let posix_environ* {.importc: "nimEnviron".}: ptr UncheckedArray[cstring]

  proc strerror*(errnum: cint): cstring {.importc: "strerror", sideEffect.}
  proc nanosleep*(req: var Timespec; rem: var Timespec): cint {.importc: "nanosleep", sideEffect.}
