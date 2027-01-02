## GCC/Clang `__atomic_*` builtin layer, shared by the allocator (memory.nim)
## and the ARC reference-counting ops (the `--mm:atomicArc` strategy). Kept as a leaf include so
## both consumers see one set of declarations regardless of include order.

type AtomMemModel* = distinct cint

var ATOMIC_RELAXED* {.importc: "__ATOMIC_RELAXED", nodecl.}: AtomMemModel
  ## No barriers or synchronization.
var ATOMIC_CONSUME* {.importc: "__ATOMIC_CONSUME", nodecl.}: AtomMemModel
  ## Data dependency only for both barrier and
  ## synchronization with another thread.
var ATOMIC_ACQUIRE* {.importc: "__ATOMIC_ACQUIRE", nodecl.}: AtomMemModel
  ## Barrier to hoisting of code and synchronizes with
  ## release (or stronger)
  ## semantic stores from another thread.
var ATOMIC_RELEASE* {.importc: "__ATOMIC_RELEASE", nodecl.}: AtomMemModel
  ## Barrier to sinking of code and synchronizes with
  ## acquire (or stronger)
  ## semantic loads from another thread.
var ATOMIC_ACQ_REL* {.importc: "__ATOMIC_ACQ_REL", nodecl.}: AtomMemModel
  ## Full barrier in both directions and synchronizes
  ## with acquire loads
  ## and release stores in another thread.
var ATOMIC_SEQ_CST* {.importc: "__ATOMIC_SEQ_CST", nodecl.}: AtomMemModel
  ## Full barrier in both directions and synchronizes
  ## with acquire loads
  ## and release stores in all threads.

# The operations are defined here, once, over pinned instruction
# fragments on the native backend (the retry loops live in
# `casLoop` below) and over the C compiler's sized `__atomic_*`
# builtins everywhere else. `std/atomics` builds its public API on
# these. The `mem` argument stays in the signatures because the C
# builtins take it; the native forms are the strongest the target
# has, so every requested order is satisfied without evaluating it.

when defined(nimNativeBackend):
  when defined(arm64):
    func ldar8(p: ptr uint8): uint8 {.instruction: "ldar".}
    func ldar16(p: ptr uint16): uint16 {.instruction: "ldar".}
    func ldar32(p: ptr uint32): uint32 {.instruction: "ldar".}
    func ldar64(p: ptr uint64): uint64 {.instruction: "ldar".}
    func stlr8(v: uint8; p: ptr uint8) {.instruction: "stlr".}
    func stlr16(v: uint16; p: ptr uint16) {.instruction: "stlr".}
    func stlr32(v: uint32; p: ptr uint32) {.instruction: "stlr".}
    func stlr64(v: uint64; p: ptr uint64) {.instruction: "stlr".}
    func ldaxr8(p: ptr uint8): uint8 {.instruction: "ldaxr".}
    func ldaxr16(p: ptr uint16): uint16 {.instruction: "ldaxr".}
    func ldaxr32(p: ptr uint32): uint32 {.instruction: "ldaxr".}
    func ldaxr64(p: ptr uint64): uint64 {.instruction: "ldaxr".}
    func stlxr8(v: uint8; p: ptr uint8): uint8 {.instruction: "stlxr".}
    func stlxr16(v: uint16; p: ptr uint16): uint16 {.instruction: "stlxr".}
    func stlxr32(v: uint32; p: ptr uint32): uint32 {.instruction: "stlxr".}
    func stlxr64(v: uint64; p: ptr uint64): uint64 {.instruction: "stlxr".}
    func dmbIns() {.instruction: "dmb".}
    func yieldIns() {.instruction: "yield".}
  when defined(arm):
    func ldrex8(p: ptr uint8): uint8 {.instruction: "ldrex".}
    func ldrex16(p: ptr uint16): uint16 {.instruction: "ldrex".}
    func ldrex32(p: ptr uint32): uint32 {.instruction: "ldrex".}
    func strex8(v: uint8; p: ptr uint8): uint8 {.instruction: "strex".}
    func strex16(v: uint16; p: ptr uint16): uint16 {.instruction: "strex".}
    func strex32(v: uint32; p: ptr uint32): uint32 {.instruction: "strex".}
    func dmbIns() {.instruction: "dmb".}
    func yieldIns() {.instruction: "yield".}
  when defined(riscv32):
    func lrwIns(p: ptr uint32): uint32 {.instruction: "lrw".}
    func scwIns(v: uint32; p: ptr uint32): uint32 {.instruction: "scw".}
    func dmbIns() {.instruction: "dmb".}
    func yieldIns() {.instruction: "yield".}
  when defined(amd64):
    func xaddIns[T](v: var T; p: ptr T): T {.instruction: "xadd".}
    func cmpxchgIns[T](exp: var T; des: T; p: ptr T) {.instruction: "cmpxchg".}
    func mfenceIns() {.instruction: "mfence".}
    func pauseIns() {.instruction: "pause".}

  func loadAcq[T](p: ptr T): T =
    when defined(arm64):
      when sizeof(T) == 8: result = cast[T](ldar64(cast[ptr uint64](p)))
      elif sizeof(T) == 4: result = cast[T](ldar32(cast[ptr uint32](p)))
      elif sizeof(T) == 2: result = cast[T](ldar16(cast[ptr uint16](p)))
      elif sizeof(T) == 1: result = cast[T](ldar8(cast[ptr uint8](p)))
      else: result = p[]
    elif defined(arm):
      dmbIns(); result = p[]; dmbIns()
    elif defined(riscv32):
      when sizeof(T) == 4: result = cast[T](lrwIns(cast[ptr uint32](p)))
      else:
        dmbIns(); result = p[]; dmbIns()
    else:
      result = p[]

  func loadExcl[T](p: ptr T): T =
    when defined(arm64):
      when sizeof(T) == 8: result = cast[T](ldaxr64(cast[ptr uint64](p)))
      elif sizeof(T) == 4: result = cast[T](ldaxr32(cast[ptr uint32](p)))
      elif sizeof(T) == 2: result = cast[T](ldaxr16(cast[ptr uint16](p)))
      else: result = cast[T](ldaxr8(cast[ptr uint8](p)))
    elif defined(arm):
      when sizeof(T) == 8:
        doAssert false, "64-bit atomics have no Cortex-M excl form"
        result = p[]
      elif sizeof(T) == 4: result = cast[T](ldrex32(cast[ptr uint32](p)))
      elif sizeof(T) == 2: result = cast[T](ldrex16(cast[ptr uint16](p)))
      else: result = cast[T](ldrex8(cast[ptr uint8](p)))
    else:
      result = p[]

  func storeExcl[T](v: T; p: ptr T): uint32 =
    when defined(arm64):
      when sizeof(T) == 8: result = uint32(stlxr64(cast[uint64](v), cast[ptr uint64](p)))
      elif sizeof(T) == 4: result = uint32(stlxr32(cast[uint32](v), cast[ptr uint32](p)))
      elif sizeof(T) == 2: result = uint32(stlxr16(cast[uint16](v), cast[ptr uint16](p)))
      else: result = uint32(stlxr8(cast[uint8](v), cast[ptr uint8](p)))
    elif defined(arm):
      when sizeof(T) == 8:
        doAssert false, "64-bit atomics have no Cortex-M excl form"
        result = 1'u32
      elif sizeof(T) == 4: result = uint32(strex32(cast[uint32](v), cast[ptr uint32](p)))
      elif sizeof(T) == 2: result = uint32(strex16(cast[uint16](v), cast[ptr uint16](p)))
      else: result = uint32(strex8(cast[uint8](v), cast[ptr uint8](p)))
    else:
      p[] = v
      result = 0'u32

  func casLoop[T](p: ptr T; expected: var T; desired: T): bool =
    ## CAS until success; `expected` is published with the actual value on
    ## every failure (the caller's retry protocol).
    # Materialised on the LL/SC paths below: a literal `nil` desired would
    # otherwise reach their uint64 casts as a bare `(nil)` operand, which
    # the typed checker refuses against a `(u 64)` binding.
    when defined(amd64):
      var e = expected
      cmpxchgIns(e, desired, p)
      result = cast[uint64](e) == cast[uint64](expected)
      expected = e
    elif defined(riscv32):
      var desiredValue = desired
      # Word-only hardware: a sub-word cell CASes its containing word,
      # preserving the neighbouring bytes by mask.
      let base = cast[uint](p) and not 3'u
      let shift = (cast[uint](p) - base) * 8
      let bits = uint(sizeof(T) * 8)
      let mask = ((1'u32 shl bits) - 1'u32) shl shift
      let desBits = (cast[uint32](desiredValue) shl shift) and mask
      while true:
        let oldW = lrwIns(cast[ptr uint32](base))
        let oldT = cast[T](oldW shr shift)
        if cast[uint64](oldT) != cast[uint64](expected):
          expected = oldT
          return false
        let newW = (oldW and not mask) or desBits
        if scwIns(newW, cast[ptr uint32](base)) == 0:
          return true
    elif defined(arm64) or defined(arm):
      var desiredValue = desired
      when defined(arm): dmbIns()
      while true:
        let old = loadExcl(p)
        if cast[uint64](old) != cast[uint64](expected):
          expected = old
          return false
        if storeExcl(desiredValue, p) == 0:
          return true
    else:
      result = cast[uint64](p[]) == cast[uint64](expected)

  func atomicLoadN*[T](p: ptr T, mem: AtomMemModel): T {.sync.} =
    discard mem
    loadAcq(p)
  func atomicStoreN*[T](p: ptr T, val: T, mem: AtomMemModel) {.sync.} =
    discard mem
    when defined(arm64):
      when sizeof(T) == 8: stlr64(cast[uint64](val), cast[ptr uint64](p))
      elif sizeof(T) == 4: stlr32(cast[uint32](val), cast[ptr uint32](p))
      elif sizeof(T) == 2: stlr16(cast[uint16](val), cast[ptr uint16](p))
      else: stlr8(cast[uint8](val), cast[ptr uint8](p))
    elif defined(arm) or defined(riscv32):
      dmbIns()
      {.cast(noSideEffect).}:
        p[] = val
      dmbIns()
    elif defined(amd64):
      {.cast(noSideEffect).}:
        p[] = val
      mfenceIns()
    else:
      {.cast(noSideEffect).}:
        p[] = val
  template exchangeImpl(p, val, mem): untyped =
    discard mem
    var expected = loadAcq(p)
    while true:
      if casLoop(p, expected, val):
        return expected
  # `noinline` on x86-64 only: the locked sequences claim RAX/R11 across
  # their operand picks, and keeping that pressure inside this frame is
  # what hot callers (the allocator's spinlocks) need; LL/SC targets
  # inline the loop like the old emitter sequences did.
  when defined(amd64):
    func atomicExchangeN*[T](p: ptr T, val: T, mem: AtomMemModel): T {.sync, noinline.} =
      exchangeImpl(p, val, mem)
    func atomicCompareExchangeN*[T](p: ptr T, expected: ptr T, desired: T,
        weak: bool, succ, fail: AtomMemModel): bool {.sync, noinline.} =
      discard (weak, succ, fail)
      {.cast(noSideEffect).}:
        result = casLoop(p, expected[], desired)
  else:
    func atomicExchangeN*[T](p: ptr T, val: T, mem: AtomMemModel): T {.sync.} =
      exchangeImpl(p, val, mem)
    func atomicCompareExchangeN*[T](p: ptr T, expected: ptr T, desired: T,
        weak: bool, succ, fail: AtomMemModel): bool {.sync.} =
      discard (weak, succ, fail)
      {.cast(noSideEffect).}:
        result = casLoop(p, expected[], desired)
  func atomicAddFetch*[T](p: ptr T, val: T, mem: AtomMemModel): T {.sync.} =
    discard mem
    when defined(amd64):
      # `xaddIns` returns the old value; its `var` operand is not written
      # back (the lowering seeds its work register from a copy), so the new
      # value is old + val, computed here.
      var t = val
      result = cast[T](cast[uint64](xaddIns(t, p)) + cast[uint64](val))
    else:
      var expected = loadAcq(p)
      while true:
        let desired = cast[T](cast[uint64](expected) + cast[uint64](val))
        if casLoop(p, expected, desired):
          return desired
  func atomicSubFetch*[T](p: ptr T, val: T, mem: AtomMemModel): T {.sync.} =
    discard mem
    when defined(amd64):
      var t = cast[T](uint64(0) - cast[uint64](val))
      result = cast[T](cast[uint64](xaddIns(t, p)) - cast[uint64](val))
    else:
      var expected = loadAcq(p)
      while true:
        let desired = cast[T](cast[uint64](expected) - cast[uint64](val))
        if casLoop(p, expected, desired):
          return desired
  func atomicFetchAddN*[T](p: ptr T, val: T, mem: AtomMemModel): T {.sync, inline.} =
    discard mem
    when defined(amd64):
      var t = val
      result = xaddIns(t, p)
    elif defined(riscv32):
      let base = cast[uint](p) and not 3'u
      let shift = (cast[uint](p) - base) * 8
      let bits = uint(sizeof(T) * 8)
      let mask = ((1'u32 shl bits) - 1'u32) shl shift
      while true:
        let oldW = lrwIns(cast[ptr uint32](base))
        let oldT = cast[T](oldW shr shift)
        let newT = cast[T](cast[uint64](oldT) + cast[uint64](val))
        let newW = (oldW and not mask) or ((cast[uint32](newT) shl shift) and mask)
        if scwIns(newW, cast[ptr uint32](base)) == 0:
          return oldT
    else:
      when defined(arm): dmbIns()
      while true:
        let old = loadExcl(p)
        var desired = cast[T](cast[uint64](old) + cast[uint64](val))
        if storeExcl(desired, p) == 0:
          return old
  func atomicFetchSubN*[T](p: ptr T, val: T, mem: AtomMemModel): T {.sync, inline.} =
    discard mem
    when defined(amd64):
      var t = cast[T](uint64(0) - cast[uint64](val))
      result = xaddIns(t, p)
    elif defined(riscv32):
      let base = cast[uint](p) and not 3'u
      let shift = (cast[uint](p) - base) * 8
      let bits = uint(sizeof(T) * 8)
      let mask = ((1'u32 shl bits) - 1'u32) shl shift
      while true:
        let oldW = lrwIns(cast[ptr uint32](base))
        let oldT = cast[T](oldW shr shift)
        let newT = cast[T](cast[uint64](oldT) - cast[uint64](val))
        let newW = (oldW and not mask) or ((cast[uint32](newT) shl shift) and mask)
        if scwIns(newW, cast[ptr uint32](base)) == 0:
          return oldT
    else:
      when defined(arm): dmbIns()
      while true:
        let old = loadExcl(p)
        var desired = cast[T](cast[uint64](old) - cast[uint64](val))
        if storeExcl(desired, p) == 0:
          return old

  func atomicThreadFenceN*(mem: AtomMemModel) {.sync.} =
    discard mem
    when defined(amd64): mfenceIns()
    elif defined(arm64) or defined(arm) or defined(riscv32): dmbIns()
  func atomicSpinHint*() =
    ## The spin-wait hint (`pause`/`yield`); nothing on a target with neither.
    when defined(amd64): pauseIns()
    elif defined(arm64) or defined(arm) or defined(riscv32): yieldIns()

else:
  # The C back end keeps the compiler's unsized `__atomic_*` builtins
  # through per-size declarations (`nodecl`: a prototype would defeat
  # builtin recognition, and a `void*` first argument defeats the
  # pointee-size deduction clang needs — hence the typed pointers).
  func cLoad1(p: ptr uint8; mem: cint): uint8 {.importc: "__atomic_load_n", nodecl.}
  func cLoad2(p: ptr uint16; mem: cint): uint16 {.importc: "__atomic_load_n", nodecl.}
  func cLoad4(p: ptr uint32; mem: cint): uint32 {.importc: "__atomic_load_n", nodecl.}
  func cLoad8(p: ptr uint64; mem: cint): uint64 {.importc: "__atomic_load_n", nodecl.}
  func cStore1(p: ptr uint8; v: uint8; mem: cint) {.importc: "__atomic_store_n", nodecl.}
  func cStore2(p: ptr uint16; v: uint16; mem: cint) {.importc: "__atomic_store_n", nodecl.}
  func cStore4(p: ptr uint32; v: uint32; mem: cint) {.importc: "__atomic_store_n", nodecl.}
  func cStore8(p: ptr uint64; v: uint64; mem: cint) {.importc: "__atomic_store_n", nodecl.}
  func cExchange1(p: ptr uint8; v: uint8; mem: cint): uint8 {.importc: "__atomic_exchange_n", nodecl.}
  func cExchange2(p: ptr uint16; v: uint16; mem: cint): uint16 {.importc: "__atomic_exchange_n", nodecl.}
  func cExchange4(p: ptr uint32; v: uint32; mem: cint): uint32 {.importc: "__atomic_exchange_n", nodecl.}
  func cExchange8(p: ptr uint64; v: uint64; mem: cint): uint64 {.importc: "__atomic_exchange_n", nodecl.}
  func cFetchAdd1(p: ptr uint8; v: uint8; mem: cint): uint8 {.importc: "__atomic_fetch_add", nodecl.}
  func cFetchAdd2(p: ptr uint16; v: uint16; mem: cint): uint16 {.importc: "__atomic_fetch_add", nodecl.}
  func cFetchAdd4(p: ptr uint32; v: uint32; mem: cint): uint32 {.importc: "__atomic_fetch_add", nodecl.}
  func cFetchAdd8(p: ptr uint64; v: uint64; mem: cint): uint64 {.importc: "__atomic_fetch_add", nodecl.}
  func cFetchSub1(p: ptr uint8; v: uint8; mem: cint): uint8 {.importc: "__atomic_fetch_sub", nodecl.}
  func cFetchSub2(p: ptr uint16; v: uint16; mem: cint): uint16 {.importc: "__atomic_fetch_sub", nodecl.}
  func cFetchSub4(p: ptr uint32; v: uint32; mem: cint): uint32 {.importc: "__atomic_fetch_sub", nodecl.}
  func cFetchSub8(p: ptr uint64; v: uint64; mem: cint): uint64 {.importc: "__atomic_fetch_sub", nodecl.}
  func cCas1(p: ptr uint8; expected: ptr uint8; desired: uint8; weak: cint;
             succ, fail: cint): bool {.importc: "__atomic_compare_exchange_n", nodecl.}
  func cCas2(p: ptr uint16; expected: ptr uint16; desired: uint16; weak: cint;
             succ, fail: cint): bool {.importc: "__atomic_compare_exchange_n", nodecl.}
  func cCas4(p: ptr uint32; expected: ptr uint32; desired: uint32; weak: cint;
             succ, fail: cint): bool {.importc: "__atomic_compare_exchange_n", nodecl.}
  func cCas8(p: ptr uint64; expected: ptr uint64; desired: uint64; weak: cint;
             succ, fail: cint): bool {.importc: "__atomic_compare_exchange_n", nodecl.}
  func cThreadFence(mem: cint) {.importc: "__atomic_thread_fence", nodecl.}

  func atomicLoadN*[T](p: ptr T, mem: AtomMemModel): T {.sync.} =
    let m = cint(mem)
    when sizeof(T) == 8: result = cast[T](cLoad8(cast[ptr uint64](p), m))
    elif sizeof(T) == 4: result = cast[T](cLoad4(cast[ptr uint32](p), m))
    elif sizeof(T) == 2: result = cast[T](cLoad2(cast[ptr uint16](p), m))
    else: result = cast[T](cLoad1(cast[ptr uint8](p), m))
  func atomicStoreN*[T](p: ptr T, val: T, mem: AtomMemModel) {.sync.} =
    let m = cint(mem)
    when sizeof(T) == 8: cStore8(cast[ptr uint64](p), cast[uint64](val), m)
    elif sizeof(T) == 4: cStore4(cast[ptr uint32](p), cast[uint32](val), m)
    elif sizeof(T) == 2: cStore2(cast[ptr uint16](p), cast[uint16](val), m)
    else: cStore1(cast[ptr uint8](p), cast[uint8](val), m)
  func atomicExchangeN*[T](p: ptr T, val: T, mem: AtomMemModel): T {.sync.} =
    let m = cint(mem)
    when sizeof(T) == 8: result = cast[T](cExchange8(cast[ptr uint64](p), cast[uint64](val), m))
    elif sizeof(T) == 4: result = cast[T](cExchange4(cast[ptr uint32](p), cast[uint32](val), m))
    elif sizeof(T) == 2: result = cast[T](cExchange2(cast[ptr uint16](p), cast[uint16](val), m))
    else: result = cast[T](cExchange1(cast[ptr uint8](p), cast[uint8](val), m))
  func atomicCompareExchangeN*[T](p: ptr T, expected: ptr T, desired: T,
      weak: bool, succ, fail: AtomMemModel): bool {.sync.} =
    let wk = (if weak: 1.cint else: 0.cint)
    let s = cint(succ)
    let f = cint(fail)
    when sizeof(T) == 8: result = cCas8(cast[ptr uint64](p), cast[ptr uint64](expected), cast[uint64](desired), wk, s, f)
    elif sizeof(T) == 4: result = cCas4(cast[ptr uint32](p), cast[ptr uint32](expected), cast[uint32](desired), wk, s, f)
    elif sizeof(T) == 2: result = cCas2(cast[ptr uint16](p), cast[ptr uint16](expected), cast[uint16](desired), wk, s, f)
    else: result = cCas1(cast[ptr uint8](p), cast[ptr uint8](expected), cast[uint8](desired), wk, s, f)
  func atomicAddFetch*[T](p: ptr T, val: T, mem: AtomMemModel): T {.sync.} =
    let m = cint(mem)
    when sizeof(T) == 8:
      result = cast[T](cast[uint64](cFetchAdd8(cast[ptr uint64](p), cast[uint64](val), m)) + cast[uint64](val))
    elif sizeof(T) == 4:
      result = cast[T](cast[uint64](cFetchAdd4(cast[ptr uint32](p), cast[uint32](val), m)) + cast[uint64](val))
    elif sizeof(T) == 2:
      result = cast[T](cast[uint64](cFetchAdd2(cast[ptr uint16](p), cast[uint16](val), m)) + cast[uint64](val))
    else:
      result = cast[T](cast[uint64](cFetchAdd1(cast[ptr uint8](p), cast[uint8](val), m)) + cast[uint64](val))
  func atomicSubFetch*[T](p: ptr T, val: T, mem: AtomMemModel): T {.sync.} =
    let m = cint(mem)
    when sizeof(T) == 8:
      result = cast[T](cast[uint64](cFetchSub8(cast[ptr uint64](p), cast[uint64](val), m)) - cast[uint64](val))
    elif sizeof(T) == 4:
      result = cast[T](cast[uint64](cFetchSub4(cast[ptr uint32](p), cast[uint32](val), m)) - cast[uint64](val))
    elif sizeof(T) == 2:
      result = cast[T](cast[uint64](cFetchSub2(cast[ptr uint16](p), cast[uint16](val), m)) - cast[uint64](val))
    else:
      result = cast[T](cast[uint64](cFetchSub1(cast[ptr uint8](p), cast[uint8](val), m)) - cast[uint64](val))
  func atomicFetchAddN*[T](p: ptr T, val: T, mem: AtomMemModel): T {.sync.} =
    let m = cint(mem)
    when sizeof(T) == 8: result = cast[T](cFetchAdd8(cast[ptr uint64](p), cast[uint64](val), m))
    elif sizeof(T) == 4: result = cast[T](cFetchAdd4(cast[ptr uint32](p), cast[uint32](val), m))
    elif sizeof(T) == 2: result = cast[T](cFetchAdd2(cast[ptr uint16](p), cast[uint16](val), m))
    else: result = cast[T](cFetchAdd1(cast[ptr uint8](p), cast[uint8](val), m))
  func atomicFetchSubN*[T](p: ptr T, val: T, mem: AtomMemModel): T {.sync.} =
    let m = cint(mem)
    when sizeof(T) == 8: result = cast[T](cFetchSub8(cast[ptr uint64](p), cast[uint64](val), m))
    elif sizeof(T) == 4: result = cast[T](cFetchSub4(cast[ptr uint32](p), cast[uint32](val), m))
    elif sizeof(T) == 2: result = cast[T](cFetchSub2(cast[ptr uint16](p), cast[uint16](val), m))
    else: result = cast[T](cFetchSub1(cast[ptr uint8](p), cast[uint8](val), m))
  func atomicThreadFenceN*(mem: AtomMemModel) {.sync.} =
    cThreadFence(cint(mem))
  func atomicSpinHint*() =
    ## Nothing to hint with through the C compiler's generic builtins.
    discard
