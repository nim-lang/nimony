#
#
#            Nim's Runtime Library
#        (c) Copyright 2012 Andreas Rumpf
#
#    See the file "copying.txt", included in this
#    distribution, for details about the copyright.
#

# Low level system locks and condition vars.

{.feature: "lenientnils".}

# {.push stackTrace: off.}

when defined(windows):
  type
    Handle = int

    # Bare kernel32 imports throughout (no `header: "<windows.h>"`), like the
    # rest of the stdlib's Windows bindings: mixing header-form and bare decls
    # in one translation unit makes the emitted prototypes clash with the SDK's.
    # `SysLock` mirrors winnt.h's RTL_CRITICAL_SECTION layout field by field,
    # so no header is needed for the type either.
    SysLock* {.final, pure, byref.} = object # CRITICAL_SECTION in WinApi
      DebugInfo: nil pointer
      LockCount: int32
      RecursionCount: int32
      OwningThread: int
      LockSemaphore: int
      SpinCount: int

    SysCond* {.byref.} = object # RTL_CONDITION_VARIABLE: a single pointer
      thePtr: Handle

  func initSysLock*(L: var SysLock) {.importc: "InitializeCriticalSection",
                                     stdcall, dynlib: "kernel32".}
    ## Initializes the lock `L`.

  func tryAcquireSysAux(L: var SysLock): int32 {.importc: "TryEnterCriticalSection",
                                                 stdcall, dynlib: "kernel32".}
    ## Tries to acquire the lock `L`.

  func tryAcquireSys*(L: var SysLock): bool {.inline.} =
    result = tryAcquireSysAux(L) != 0'i32

  func acquireSys*(L: var SysLock) {.importc: "EnterCriticalSection",
                                    stdcall, dynlib: "kernel32".}
    ## Acquires the lock `L`.

  func releaseSys*(L: var SysLock) {.importc: "LeaveCriticalSection",
                                    stdcall, dynlib: "kernel32".}
    ## Releases the lock `L`.

  func deinitSys*(L: SysLock) {.importc: "DeleteCriticalSection",
                                   stdcall, dynlib: "kernel32".}

  func initializeConditionVariable(
    conditionVariable: var SysCond
  ) {.stdcall, noSideEffect, importc: "InitializeConditionVariable", dynlib: "kernel32".}

  func sleepConditionVariableCS(
    conditionVariable: var SysCond,
    PCRITICAL_SECTION: var SysLock,
    dwMilliseconds: int
  ): int32 {.stdcall, noSideEffect, importc: "SleepConditionVariableCS", dynlib: "kernel32".}


  func signalSysCond*(hEvent: var SysCond) {.stdcall, noSideEffect,
    importc: "WakeConditionVariable", dynlib: "kernel32".}

  func broadcastSysCond*(hEvent: var SysCond) {.stdcall, noSideEffect,
    importc: "WakeAllConditionVariable", dynlib: "kernel32".}

  func initSysCond*(cond: var SysCond) {.inline.} =
    initializeConditionVariable(cond)
  func deinitSysCond*(cond: SysCond) {.inline.} =
    discard
  func waitSysCond*(cond: var SysCond, lock: var SysLock) =
    discard sleepConditionVariableCS(cond, lock, -1'i32)

elif defined(genode):
  const
    Header = "genode_cpp/syslocks.h"
  type
    SysLock* {.importcpp: "Nim::SysLock", pure, final,
              header: Header.} = object
    SysCond* {.importcpp: "Nim::SysCond", pure, final,
              header: Header.} = object

  func initSysLock*(L: var SysLock) = discard
  func deinitSys*(L: SysLock) = discard
  func acquireSys*(L: var SysLock) {.noSideEffect, importcpp.}
  func tryAcquireSys*(L: var SysLock): bool {.noSideEffect, importcpp.}
  func releaseSys*(L: var SysLock) {.noSideEffect, importcpp.}

  func initSysCond*(L: var SysCond) = discard
  func deinitSysCond*(L: SysCond) = discard
  func waitSysCond*(cond: var SysCond, lock: var SysLock) {.
    noSideEffect, importcpp.}
  func signalSysCond*(cond: var SysCond) {.
    noSideEffect, importcpp.}
  func broadcastSysCond*(cond: var SysCond) {.
    noSideEffect, importcpp.}

elif not defined(illumos):
  # Freestanding, libc-header-free locks built directly on the kernel futex
  # primitive instead of pthread. `SysLock`/`SysCond` are plain 32-bit words, so
  # there is no opaque libc struct to `importc` and no fixed ABI layout to track.
  # The uncontended paths are pure userspace atomics; only contention enters the
  # kernel — matching how this build already binds raw syscalls in `posix.nim`.
  #
  # Mutex: Drepper's 3-state futex mutex ("Futexes Are Tricky", mutex3).
  # Condvar: the sequence-counter algorithm (generation bumped per signal; the
  # futex compare-and-wait closes the release/wait race, spurious wakeups are
  # permitted by condvar semantics).
  import std / atomics

  type
    SysLock* = object
      state: uint32  ## 0 = free, 1 = locked (no waiters), 2 = locked (waiters)
      recursive: bool  ## set via `setSysLockType` for RLock
      owner: int       ## owning thread token while held (0 = none); recursive only
      count: int       ## recursion depth; recursive only
    SysCond* = object
      gen: uint32    ## generation counter, bumped on every signal/broadcast
    SysLockAttr* = object
      recursive: bool
    SysCondAttr* = object
    SysLockType* = distinct cint

  const SysLockType_Reentrant* = SysLockType(1)

  # A thread-local byte gives every thread a unique, non-zero address to use as
  # its identity token — no `gettid` syscall and no pthread dependency.
  var tlsSelf {.threadvar.}: byte
  proc selfToken(): int {.inline.} = cast[int](addr tlsSelf)

  when defined(wasm32) and defined(standalone):
    # Single-threaded wasm: there is exactly one thread, so a contended lock
    # is a self-deadlock bug, not a wait condition. futexWait returning
    # immediately preserves the callers' re-check loops (they'll spin on the
    # bug rather than silently corrupt), and wake has no one to wake.
    proc futexWait(p: var uint32; expected: uint32) {.inline.} =
      discard
    proc futexWake(p: var uint32; all: bool) {.inline.} =
      discard
  elif defined(linux):
    const
      FUTEX_WAIT_PRIVATE = clong(128)  # FUTEX_WAIT or FUTEX_PRIVATE_FLAG
      FUTEX_WAKE_PRIVATE = clong(129)  # FUTEX_WAKE or FUTEX_PRIVATE_FLAG

    # There is no libc function literally named `futex`; the two backends reach the
    # kernel primitive differently:
    when defined(nimNoLibc):
      # Native (arkham) backend: no libc. arkham can't model the generic
      # `syscall(number, …)` form (number-as-first-arg), so we declare a *named*
      # `futex` proc it recognizes via its syscall-number table — args map straight
      # to the kernel ABI registers (uaddr→rdi/x0, op→rsi/x1, val→rdx/x2,
      # timeout→r10/x3, which the futex arguments line up with exactly).
      proc futex(uaddr: ptr uint32; op, val: clong; timeout: pointer): clong {.
        importc: "futex", sideEffect.}
    else:
      # C backend: libc is linked (even though the rest of the stdlib is raw-syscall
      # based), so go through glibc's generic `syscall()` wrapper with the baked-in
      # `SYS_futex` number — no libc `futex` symbol required.
      const SYS_futex = when defined(amd64): clong(202)
                        elif defined(arm64): clong(98)
                        elif defined(i386) or defined(arm): clong(240)
                        else: clong(202)
      proc syscall(number: clong): clong {.
        importc: "syscall", varargs, sideEffect.}
      proc futex(uaddr: ptr uint32; op, val: clong; timeout: pointer): clong {.inline.} =
        syscall(SYS_futex, uaddr, op, val, timeout)

    proc futexWait(p: var uint32; expected: uint32) {.inline.} =
      # Blocks while `p == expected`; returns spuriously, callers re-check.
      discard futex(addr p, FUTEX_WAIT_PRIVATE, clong(expected), nil)
    proc futexWake(p: var uint32; all: bool) {.inline.} =
      let count = if all: clong(high(int32)) else: clong(1)
      discard futex(addr p, FUTEX_WAKE_PRIVATE, count, nil)

  elif defined(osx):
    # Darwin's `__ulock_*` (libsystem_kernel) — the same primitive libdispatch
    # and libc++ use. Bare header-free `importc`: they are real libSystem symbols
    # so they link with no `<sys/ulock.h>` (which is private anyway). `ULF_NO_ERRNO`
    # makes them return `-errno` directly, so no libc `errno` TLS is touched.
    const
      UL_COMPARE_AND_WAIT = uint32(1)
      ULF_WAKE_ALL = uint32(0x00000100)
      ULF_NO_ERRNO = uint32(0x01000000)
    proc ulock_wait(operation: uint32; ad: pointer; value: uint64;
                    timeout: uint32): cint {.importc: "__ulock_wait", sideEffect.}
    proc ulock_wake(operation: uint32; ad: pointer; wakeValue: uint64): cint {.
      importc: "__ulock_wake", sideEffect.}

    proc futexWait(p: var uint32; expected: uint32) {.inline.} =
      discard ulock_wait(UL_COMPARE_AND_WAIT or ULF_NO_ERRNO, addr p,
                         uint64(expected), 0'u32)
    proc futexWake(p: var uint32; all: bool) {.inline.} =
      let op = if all: UL_COMPARE_AND_WAIT or ULF_WAKE_ALL or ULF_NO_ERRNO
               else: UL_COMPARE_AND_WAIT or ULF_NO_ERRNO
      discard ulock_wake(op, addr p, 0'u64)

  elif defined(freebsd):
    # FreeBSD's `_umtx_op(2)` — the primitive its own libthr builds on, and an
    # exported libc symbol, so it binds header-free. The `_PRIVATE` ops are the
    # process-local variants, like Linux's FUTEX_*_PRIVATE.
    const
      UMTX_OP_WAIT_UINT_PRIVATE = cint(15)
      UMTX_OP_WAKE_PRIVATE = cint(16)
    proc umtx_op(obj: pointer; op: cint; val: culong;
                 uaddr, uaddr2: nil pointer): cint {.importc: "_umtx_op", sideEffect.}

    proc futexWait(p: var uint32; expected: uint32) {.inline.} =
      discard umtx_op(addr p, UMTX_OP_WAIT_UINT_PRIVATE, culong(expected), nil, nil)
    proc futexWake(p: var uint32; all: bool) {.inline.} =
      let count = if all: culong(high(int32)) else: culong(1)
      discard umtx_op(addr p, UMTX_OP_WAKE_PRIVATE, count, nil, nil)

  # ---- mutex3 core (non-reentrant) ----
  proc lockSlow(L: var SysLock; c: var uint32) {.inline.} =
    if c != 2'u32:
      c = atomicExchange(L.state, 2'u32, moAcquire)
    while c != 0'u32:
      futexWait(L.state, 2'u32)
      c = atomicExchange(L.state, 2'u32, moAcquire)

  proc rawAcquire(L: var SysLock) {.inline.} =
    var c = 0'u32
    if not atomicCompareExchange(L.state, c, 1'u32, moAcquire, moRelaxed):
      lockSlow(L, c)

  proc rawTryAcquire(L: var SysLock): bool {.inline.} =
    var expected = 0'u32
    result = atomicCompareExchange(L.state, expected, 1'u32, moAcquire, moRelaxed)

  proc rawRelease(L: var SysLock) {.inline.} =
    if atomicFetchSub(L.state, 1'u32, moRelease) != 1'u32:
      atomicStore(L.state, 0'u32, moRelease)
      futexWake(L.state, false)

  # ---- public lock API (adds reentrancy for RLock) ----
  # `std/rlocks` declares its wrappers as `func`, so these must be `noSideEffect`
  # like the pthread branch's `importc` ops; the underlying syscalls/atomics are
  # cast accordingly (the same convention `posix.nim` uses for raw syscalls).
  func initSysLock*(L: var SysLock, attr: ptr SysLockAttr = nil) =
    L.state = 0'u32
    L.owner = 0
    L.count = 0
    L.recursive = attr != nil and attr.recursive

  func deinitSys*(L: SysLock) = discard

  func acquireSys*(L: var SysLock) =
    {.cast(noSideEffect).}:
      if L.recursive:
        let me = selfToken()
        if atomicLoad(L.owner, moRelaxed) == me:
          inc L.count
          return
        rawAcquire(L)
        atomicStore(L.owner, me, moRelaxed)
        L.count = 1
      else:
        rawAcquire(L)

  func tryAcquireSys*(L: var SysLock): bool =
    {.cast(noSideEffect).}:
      if L.recursive:
        let me = selfToken()
        if atomicLoad(L.owner, moRelaxed) == me:
          inc L.count
          return true
        if rawTryAcquire(L):
          atomicStore(L.owner, me, moRelaxed)
          L.count = 1
          return true
        return false
      else:
        result = rawTryAcquire(L)

  func releaseSys*(L: var SysLock) =
    {.cast(noSideEffect).}:
      if L.recursive:
        dec L.count
        if L.count > 0: return
        atomicStore(L.owner, 0, moRelaxed)  # clear owner before the futex word
        rawRelease(L)
      else:
        rawRelease(L)

  # ---- rlocks attribute machinery (used by std/rlocks under `posix`) ----
  func initSysLockAttr*(a: var SysLockAttr) = a.recursive = false
  func setSysLockType*(a: var SysLockAttr, t: SysLockType) =
    a.recursive = cint(t) == cint(SysLockType_Reentrant)

  # ---- condition variables (sequence-counter futex) ----
  # Deliberate procs: these are synchronization primitives, not pure helpers,
  # even when the current implementation only touches the `var` parameter.
  proc initSysCond*(cond: var SysCond, cond_attr: ptr SysCondAttr = nil) =
    cond.gen = 0'u32
  proc deinitSysCond*(cond: SysCond) = discard

  proc waitSysCond*(cond: var SysCond, lock: var SysLock) =
    let observed = atomicLoad(cond.gen, moAcquire)
    releaseSys(lock)
    futexWait(cond.gen, observed)
    acquireSys(lock)

  proc signalSysCond*(cond: var SysCond) =
    discard atomicFetchAdd(cond.gen, 1'u32, moRelease)
    futexWake(cond.gen, false)

  proc broadcastSysCond*(cond: var SysCond) =
    discard atomicFetchAdd(cond.gen, 1'u32, moRelease)
    futexWake(cond.gen, true)

else:
  # pthread structures as fixed-size opaque blobs. The sizes are frozen ABI
  # (glibc's __SIZEOF_PTHREAD_MUTEX_T family; Darwin's _PTHREAD_MUTEX_SIZE
  # plus the long signature field): pthread_*_init only ever writes within
  # them and every other call takes a pointer. int64 elements give the
  # alignment both ABIs require.
  when defined(osx):
    type
      SysLockObj {.pure, final, byref.} = object ## pthread_mutex_t (64 B)
        abi: array[8, int64]
      SysCondObj {.pure, final, byref.} = object ## pthread_cond_t (48 B)
        abi: array[6, int64]
  elif defined(illumos):
    type
      SysLockObj {.pure, final, byref.} = object # pthread_mutex_t: 24 B
        abi: array[3, int64]
      SysCondObj {.pure, final, byref.} = object # pthread_cond_t: 16 B
        abi: array[2, int64]
  elif defined(arm64):
    type
      SysLockObj {.pure, final, byref.} = object ## pthread_mutex_t: 48 B on
        abi: array[6, int64]                     ## aarch64 glibc (not x86_64's
                                                 ## 40; musl's 40 fits inside)
      SysCondObj {.pure, final, byref.} = object ## pthread_cond_t (48 B)
        abi: array[6, int64]
  elif defined(amd64):
    type
      SysLockObj {.pure, final, byref.} = object ## pthread_mutex_t (40 B)
        abi: array[5, int64]
      SysCondObj {.pure, final, byref.} = object ## pthread_cond_t (48 B)
        abi: array[6, int64]
  else: # Linux 32-bit (i386)
    type
      SysLockObj {.pure, final, byref.} = object ## pthread_mutex_t (24 B)
        abi: array[3, int64]
      SysCondObj {.pure, final, byref.} = object ## pthread_cond_t (48 B)
        abi: array[6, int64]
  type
    SysLockAttr* {.pure, final.} = object ## pthread_mutexattr_t: 4 B on
      abi: array[2, int64]                ## glibc, 16 B on Darwin; oversized
                                          ## + 8-aligned covers both (init
                                          ## writes at most its own size)
    SysCondAttr {.pure, final.} = object ## pthread_condattr_t: same deal
      abi: array[2, int64]

    SysLockType = distinct cint

  func initSysLockAux(L: var SysLockObj, attr: ptr SysLockAttr) {.
    importc: "pthread_mutex_init", noSideEffect.}
  func deinitSysAux(L: SysLockObj) {.noSideEffect,
    importc: "pthread_mutex_destroy".}

  func acquireSysAux(L: var SysLockObj) {.noSideEffect,
    importc: "pthread_mutex_lock".}
  func tryAcquireSysAux(L: var SysLockObj): cint {.noSideEffect,
    importc: "pthread_mutex_trylock".}

  func releaseSysAux(L: var SysLockObj) {.noSideEffect,
    importc: "pthread_mutex_unlock".}

  when defined(ios):
    # iOS will behave badly if sync primitives are moved in memory. In order
    # to prevent this once and for all, we're doing an extra malloc when
    # initializing the primitive.
    type
      SysLock* = ptr SysLockObj
      SysCond* = ptr SysCondObj

    when not declared(c_malloc):
      func c_malloc(size: csize_t): pointer {.
        importc: "malloc", header: "<stdlib.h>".}
      func c_free(p: pointer) {.
        importc: "free", header: "<stdlib.h>".}

    func initSysLock*(L: var SysLock, attr: ptr SysLockAttr = nil) =
      L = cast[SysLock](c_malloc(csize_t(sizeof(SysLockObj))))
      initSysLockAux(L[], attr)

    func deinitSys*(L: SysLock) =
      deinitSysAux(L[])
      c_free(L)

    template acquireSys*(L: var SysLock) =
      acquireSysAux(L[])
    template tryAcquireSys*(L: var SysLock): bool =
      tryAcquireSysAux(L[]) == 0'i32
    template releaseSys*(L: var SysLock) =
      releaseSysAux(L[])
  else:
    type
      SysLock* = SysLockObj
      SysCond* = SysCondObj

    template initSysLock*(L: var SysLock, attr: ptr SysLockAttr = nil) =
      initSysLockAux(L, attr)
    template deinitSys*(L: SysLock) =
      deinitSysAux(L)
    template acquireSys*(L: var SysLock) =
      acquireSysAux(L)
    template tryAcquireSys*(L: var SysLock): bool =
      tryAcquireSysAux(L) == 0'i32
    template releaseSys*(L: var SysLock) =
      releaseSysAux(L)

  # rlocks
  const SysLockType_Reentrant* = SysLockType(
    when defined(osx) or defined(freebsd): 2 elif defined(illumos): 4 else: 1)  ## PTHREAD_MUTEX_RECURSIVE
  func initSysLockAttr*(a: var SysLockAttr) {.
    importc: "pthread_mutexattr_init", noSideEffect.}
  func setSysLockType*(a: var SysLockAttr, t: SysLockType) {.
    importc: "pthread_mutexattr_settype", noSideEffect.}

  # locks
  func initSysCondAux(cond: var SysCondObj, cond_attr: ptr SysCondAttr = nil) {.
    importc: "pthread_cond_init", noSideEffect.}
  func deinitSysCondAux(cond: SysCondObj) {.noSideEffect,
    importc: "pthread_cond_destroy".}

  func waitSysCondAux(cond: var SysCondObj, lock: var SysLockObj): cint {.
    importc: "pthread_cond_wait", noSideEffect.}
  func signalSysCondAux(cond: var SysCondObj) {.
    importc: "pthread_cond_signal", noSideEffect.}
  func broadcastSysCondAux(cond: var SysCondObj) {.
    importc: "pthread_cond_broadcast", noSideEffect.}

  when defined(ios):
    func initSysCond*(cond: var SysCond, cond_attr: ptr SysCondAttr = nil) =
      cond = cast[SysCond](c_malloc(csize_t(sizeof(SysCondObj))))
      initSysCondAux(cond[], cond_attr)

    func deinitSysCond*(cond: SysCond) =
      deinitSysCondAux(cond[])
      c_free(cond)

    template waitSysCond*(cond: var SysCond, lock: var SysLock) =
      discard waitSysCondAux(cond[], lock[])
    template signalSysCond*(cond: var SysCond) =
      signalSysCondAux(cond[])
    template broadcastSysCond*(cond: var SysCond) =
      broadcastSysCondAux(cond[])
  else:
    template initSysCond*(cond: var SysCond, cond_attr: ptr SysCondAttr = nil) =
      initSysCondAux(cond, cond_attr)
    template deinitSysCond*(cond: SysCond) =
      deinitSysCondAux(cond)

    template waitSysCond*(cond: var SysCond, lock: var SysLock) =
      discard waitSysCondAux(cond, lock)
    template signalSysCond*(cond: var SysCond) =
      signalSysCondAux(cond)
    template broadcastSysCond*(cond: var SysCond) =
      broadcastSysCondAux(cond)

# {.pop.}
