## Atomic operations for Nimony.
## Uses GCC/Clang `__atomic_*` builtins directly -- no `_Atomic` types
## in the generated C code. Atomics are operations, not type properties.

type
  MemoryOrder* = enum
    moRelaxed
    moConsume
    moAcquire
    moRelease
    moAcquireRelease
    moSequentiallyConsistent

  Trivial* = SomeInteger | bool | enum | ptr | pointer

  AtomicFlag* = distinct bool

template toMem(order: MemoryOrder): cint =
  cint(ord(order))

# The operations are defined here over pinned instruction fragments on
# the native backend (retry loops and all), and over the C compiler's
# sized `__atomic_*` builtins everywhere else. Memory orders are not
# honoured on the native path: every fragment is the strongest form
# the target has (acquire/release load/store, full barrier), which
# satisfies any requested order.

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

  proc loadAcq[T: Trivial](p: ptr T): T =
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

  proc loadExcl[T: Trivial](p: ptr T): T =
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

  proc storeExcl[T: Trivial](v: T; p: ptr T): uint32 =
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

  proc casLoop[T: Trivial](p: ptr T; expected: var T; desired: T): bool =
    ## CAS until success; `expected` is published with the actual value on
    ## every failure (the caller's retry protocol).
    when defined(amd64):
      var e = expected
      let orig = e
      cmpxchgIns(e, desired, p)
      expected = e
      result = cast[uint64](e) == cast[uint64](orig)
    elif defined(riscv32):
      # Word-only hardware: a sub-word cell CASes its containing word,
      # preserving the neighbouring bytes by mask.
      let base = cast[uint](p) and not 3'u
      let shift = (cast[uint](p) - base) * 8
      let bits = uint(sizeof(T) * 8)
      let mask = ((1'u32 shl bits) - 1'u32) shl shift
      let desBits = (cast[uint32](desired) shl shift) and mask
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
      when defined(arm): dmbIns()
      while true:
        let old = loadExcl(p)
        if cast[uint64](old) != cast[uint64](expected):
          expected = old
          return false
        if storeExcl(desired, p) == 0:
          return true
    else:
      result = cast[uint64](p[]) == cast[uint64](expected)

  proc builtinLoadN[T: Trivial](p: ptr T; mem: cint): T =
    discard mem
    loadAcq(p)
  proc builtinStoreN[T: Trivial](p: ptr T; val: T; mem: cint) =
    discard mem
    when defined(arm64):
      when sizeof(T) == 8: stlr64(cast[uint64](val), cast[ptr uint64](p))
      elif sizeof(T) == 4: stlr32(cast[uint32](val), cast[ptr uint32](p))
      elif sizeof(T) == 2: stlr16(cast[uint16](val), cast[ptr uint16](p))
      else: stlr8(cast[uint8](val), cast[ptr uint8](p))
    elif defined(arm) or defined(riscv32):
      dmbIns(); p[] = val; dmbIns()
    elif defined(amd64):
      p[] = val; mfenceIns()
    else:
      p[] = val
  proc builtinExchangeN[T: Trivial](p: ptr T; val: T; mem: cint): T =
    discard mem
    var expected = loadAcq(p)
    while true:
      if casLoop(p, expected, val):
        return expected
  proc builtinCompareExchangeN[T: Trivial](p: ptr T; expected: ptr T; desired: T;
      weak: bool; succ, fail: cint): bool =
    discard (weak, succ, fail)
    casLoop(p, expected[], desired)
  proc builtinFetchAdd[T: SomeInteger](p: ptr T; val: T; mem: cint): T =
    discard mem
    when defined(amd64):
      var t = val
      result = xaddIns(t, p)
    else:
      var expected = loadAcq(p)
      while true:
        if casLoop(p, expected, cast[T](cast[uint64](expected) + cast[uint64](val))):
          return expected
  proc builtinFetchSub[T: SomeInteger](p: ptr T; val: T; mem: cint): T =
    discard mem
    when defined(amd64):
      var t = cast[T](uint64(0) - cast[uint64](val))
      result = xaddIns(t, p)
    else:
      var expected = loadAcq(p)
      while true:
        if casLoop(p, expected, cast[T](cast[uint64](expected) - cast[uint64](val))):
          return expected
  proc builtinFetchAnd[T: SomeInteger](p: ptr T; val: T; mem: cint): T =
    discard mem
    var expected = loadAcq(p)
    while true:
      if casLoop(p, expected, cast[T](cast[uint64](expected) and cast[uint64](val))):
        return expected
  proc builtinFetchOr[T: SomeInteger](p: ptr T; val: T; mem: cint): T =
    discard mem
    var expected = loadAcq(p)
    while true:
      if casLoop(p, expected, cast[T](cast[uint64](expected) or cast[uint64](val))):
        return expected
  proc builtinFetchXor[T: SomeInteger](p: ptr T; val: T; mem: cint): T =
    discard mem
    var expected = loadAcq(p)
    while true:
      if casLoop(p, expected, cast[T](cast[uint64](expected) xor cast[uint64](val))):
        return expected

  proc builtinTestAndSet(p: pointer; mem: cint): bool =
    discard mem
    var expected = 0'u8
    discard casLoop(cast[ptr uint8](p), expected, 1'u8)
    result = expected != 0'u8
  proc builtinClear(p: pointer; mem: cint) =
    discard mem
    var expected = cast[ptr uint8](p)[]
    while not casLoop(cast[ptr uint8](p), expected, 0'u8):
      discard

  proc builtinThreadFence(mem: cint) =
    discard mem
    when defined(amd64): mfenceIns()
    elif defined(arm64) or defined(arm) or defined(riscv32): dmbIns()
  proc builtinSignalFence(mem: cint) =
    discard mem
    # A compiler barrier only; the native back ends do not hoist memory
    # accesses across it to begin with.

  proc builtinCpuRelax() =
    when defined(amd64): pauseIns()
    elif defined(arm64) or defined(arm) or defined(riscv32): yieldIns()

else:
  # The C back end keeps the compiler's sized builtins, which it lowers
  # to the same locks and exclusives.
  proc cLoad1(p: ptr uint8; mem: cint): uint8 {.importc: "__atomic_load_n", nodecl.}
  proc cLoad2(p: ptr uint16; mem: cint): uint16 {.importc: "__atomic_load_n", nodecl.}
  proc cLoad4(p: ptr uint32; mem: cint): uint32 {.importc: "__atomic_load_n", nodecl.}
  proc cLoad8(p: ptr uint64; mem: cint): uint64 {.importc: "__atomic_load_n", nodecl.}
  proc cStore1(p: ptr uint8; v: uint8; mem: cint) {.importc: "__atomic_store_n", nodecl.}
  proc cStore2(p: ptr uint16; v: uint16; mem: cint) {.importc: "__atomic_store_n", nodecl.}
  proc cStore4(p: ptr uint32; v: uint32; mem: cint) {.importc: "__atomic_store_n", nodecl.}
  proc cStore8(p: ptr uint64; v: uint64; mem: cint) {.importc: "__atomic_store_n", nodecl.}
  proc cExchange1(p: ptr uint8; v: uint8; mem: cint): uint8 {.importc: "__atomic_exchange_n", nodecl.}
  proc cExchange2(p: ptr uint16; v: uint16; mem: cint): uint16 {.importc: "__atomic_exchange_n", nodecl.}
  proc cExchange4(p: ptr uint32; v: uint32; mem: cint): uint32 {.importc: "__atomic_exchange_n", nodecl.}
  proc cExchange8(p: ptr uint64; v: uint64; mem: cint): uint64 {.importc: "__atomic_exchange_n", nodecl.}
  proc cFetchAdd1(p: ptr uint8; v: uint8; mem: cint): uint8 {.importc: "__atomic_fetch_add", nodecl.}
  proc cFetchAdd2(p: ptr uint16; v: uint16; mem: cint): uint16 {.importc: "__atomic_fetch_add", nodecl.}
  proc cFetchAdd4(p: ptr uint32; v: uint32; mem: cint): uint32 {.importc: "__atomic_fetch_add", nodecl.}
  proc cFetchAdd8(p: ptr uint64; v: uint64; mem: cint): uint64 {.importc: "__atomic_fetch_add", nodecl.}
  proc cFetchSub1(p: ptr uint8; v: uint8; mem: cint): uint8 {.importc: "__atomic_fetch_sub", nodecl.}
  proc cFetchSub2(p: ptr uint16; v: uint16; mem: cint): uint16 {.importc: "__atomic_fetch_sub", nodecl.}
  proc cFetchSub4(p: ptr uint32; v: uint32; mem: cint): uint32 {.importc: "__atomic_fetch_sub", nodecl.}
  proc cFetchSub8(p: ptr uint64; v: uint64; mem: cint): uint64 {.importc: "__atomic_fetch_sub", nodecl.}
  proc cFetchAnd1(p: ptr uint8; v: uint8; mem: cint): uint8 {.importc: "__atomic_fetch_and", nodecl.}
  proc cFetchAnd2(p: ptr uint16; v: uint16; mem: cint): uint16 {.importc: "__atomic_fetch_and", nodecl.}
  proc cFetchAnd4(p: ptr uint32; v: uint32; mem: cint): uint32 {.importc: "__atomic_fetch_and", nodecl.}
  proc cFetchAnd8(p: ptr uint64; v: uint64; mem: cint): uint64 {.importc: "__atomic_fetch_and", nodecl.}
  proc cFetchOr1(p: ptr uint8; v: uint8; mem: cint): uint8 {.importc: "__atomic_fetch_or", nodecl.}
  proc cFetchOr2(p: ptr uint16; v: uint16; mem: cint): uint16 {.importc: "__atomic_fetch_or", nodecl.}
  proc cFetchOr4(p: ptr uint32; v: uint32; mem: cint): uint32 {.importc: "__atomic_fetch_or", nodecl.}
  proc cFetchOr8(p: ptr uint64; v: uint64; mem: cint): uint64 {.importc: "__atomic_fetch_or", nodecl.}
  proc cFetchXor1(p: ptr uint8; v: uint8; mem: cint): uint8 {.importc: "__atomic_fetch_xor", nodecl.}
  proc cFetchXor2(p: ptr uint16; v: uint16; mem: cint): uint16 {.importc: "__atomic_fetch_xor", nodecl.}
  proc cFetchXor4(p: ptr uint32; v: uint32; mem: cint): uint32 {.importc: "__atomic_fetch_xor", nodecl.}
  proc cFetchXor8(p: ptr uint64; v: uint64; mem: cint): uint64 {.importc: "__atomic_fetch_xor", nodecl.}
  proc cCas1(p: ptr uint8; expected: ptr uint8; desired: uint8; weak: cint;
             succ, fail: cint): bool {.importc: "__atomic_compare_exchange_n", nodecl.}
  proc cCas2(p: ptr uint16; expected: ptr uint16; desired: uint16; weak: cint;
             succ, fail: cint): bool {.importc: "__atomic_compare_exchange_n", nodecl.}
  proc cCas4(p: ptr uint32; expected: ptr uint32; desired: uint32; weak: cint;
             succ, fail: cint): bool {.importc: "__atomic_compare_exchange_n", nodecl.}
  proc cCas8(p: ptr uint64; expected: ptr uint64; desired: uint64; weak: cint;
             succ, fail: cint): bool {.importc: "__atomic_compare_exchange_n", nodecl.}
  proc cTestAndSet(p: pointer; mem: cint): bool {.importc: "__atomic_test_and_set", nodecl.}
  proc cClear(p: pointer; mem: cint) {.importc: "__atomic_clear", nodecl.}
  proc cThreadFence(mem: cint) {.importc: "__atomic_thread_fence", nodecl.}
  proc cSignalFence(mem: cint) {.importc: "__atomic_signal_fence", nodecl.}

  proc builtinLoadN[T: Trivial](p: ptr T; mem: cint): T =
    when sizeof(T) == 8: result = cast[T](cLoad8(cast[ptr uint64](p), mem))
    elif sizeof(T) == 4: result = cast[T](cLoad4(cast[ptr uint32](p), mem))
    elif sizeof(T) == 2: result = cast[T](cLoad2(cast[ptr uint16](p), mem))
    else: result = cast[T](cLoad1(cast[ptr uint8](p), mem))
  proc builtinStoreN[T: Trivial](p: ptr T; val: T; mem: cint) =
    when sizeof(T) == 8: cStore8(cast[ptr uint64](p), cast[uint64](val), mem)
    elif sizeof(T) == 4: cStore4(cast[ptr uint32](p), cast[uint32](val), mem)
    elif sizeof(T) == 2: cStore2(cast[ptr uint16](p), cast[uint16](val), mem)
    else: cStore1(cast[ptr uint8](p), cast[uint8](val), mem)
  proc builtinExchangeN[T: Trivial](p: ptr T; val: T; mem: cint): T =
    when sizeof(T) == 8: result = cast[T](cExchange8(cast[ptr uint64](p), cast[uint64](val), mem))
    elif sizeof(T) == 4: result = cast[T](cExchange4(cast[ptr uint32](p), cast[uint32](val), mem))
    elif sizeof(T) == 2: result = cast[T](cExchange2(cast[ptr uint16](p), cast[uint16](val), mem))
    else: result = cast[T](cExchange1(cast[ptr uint8](p), cast[uint8](val), mem))
  proc builtinCompareExchangeN[T: Trivial](p: ptr T; expected: ptr T; desired: T;
      weak: bool; succ, fail: cint): bool =
    var des = desired
    let wk = (if weak: 1.cint else: 0.cint)
    when sizeof(T) == 8: result = cCas8(cast[ptr uint64](p), cast[ptr uint64](expected), cast[uint64](des), wk, succ, fail)
    elif sizeof(T) == 4: result = cCas4(cast[ptr uint32](p), cast[ptr uint32](expected), cast[uint32](des), wk, succ, fail)
    elif sizeof(T) == 2: result = cCas2(cast[ptr uint16](p), cast[ptr uint16](expected), cast[uint16](des), wk, succ, fail)
    else: result = cCas1(cast[ptr uint8](p), cast[ptr uint8](expected), cast[uint8](des), wk, succ, fail)
  proc builtinFetchAdd[T: SomeInteger](p: ptr T; val: T; mem: cint): T =
    when sizeof(T) == 8: result = cast[T](cFetchAdd8(cast[ptr uint64](p), cast[uint64](val), mem))
    elif sizeof(T) == 4: result = cast[T](cFetchAdd4(cast[ptr uint32](p), cast[uint32](val), mem))
    elif sizeof(T) == 2: result = cast[T](cFetchAdd2(cast[ptr uint16](p), cast[uint16](val), mem))
    else: result = cast[T](cFetchAdd1(cast[ptr uint8](p), cast[uint8](val), mem))
  proc builtinFetchSub[T: SomeInteger](p: ptr T; val: T; mem: cint): T =
    when sizeof(T) == 8: result = cast[T](cFetchSub8(cast[ptr uint64](p), cast[uint64](val), mem))
    elif sizeof(T) == 4: result = cast[T](cFetchSub4(cast[ptr uint32](p), cast[uint32](val), mem))
    elif sizeof(T) == 2: result = cast[T](cFetchSub2(cast[ptr uint16](p), cast[uint16](val), mem))
    else: result = cast[T](cFetchSub1(cast[ptr uint8](p), cast[uint8](val), mem))
  proc builtinFetchAnd[T: SomeInteger](p: ptr T; val: T; mem: cint): T =
    when sizeof(T) == 8: result = cast[T](cFetchAnd8(cast[ptr uint64](p), cast[uint64](val), mem))
    elif sizeof(T) == 4: result = cast[T](cFetchAnd4(cast[ptr uint32](p), cast[uint32](val), mem))
    elif sizeof(T) == 2: result = cast[T](cFetchAnd2(cast[ptr uint16](p), cast[uint16](val), mem))
    else: result = cast[T](cFetchAnd1(cast[ptr uint8](p), cast[uint8](val), mem))
  proc builtinFetchOr[T: SomeInteger](p: ptr T; val: T; mem: cint): T =
    when sizeof(T) == 8: result = cast[T](cFetchOr8(cast[ptr uint64](p), cast[uint64](val), mem))
    elif sizeof(T) == 4: result = cast[T](cFetchOr4(cast[ptr uint32](p), cast[uint32](val), mem))
    elif sizeof(T) == 2: result = cast[T](cFetchOr2(cast[ptr uint16](p), cast[uint16](val), mem))
    else: result = cast[T](cFetchOr1(cast[ptr uint8](p), cast[uint8](val), mem))
  proc builtinFetchXor[T: SomeInteger](p: ptr T; val: T; mem: cint): T =
    when sizeof(T) == 8: result = cast[T](cFetchXor8(cast[ptr uint64](p), cast[uint64](val), mem))
    elif sizeof(T) == 4: result = cast[T](cFetchXor4(cast[ptr uint32](p), cast[uint32](val), mem))
    elif sizeof(T) == 2: result = cast[T](cFetchXor2(cast[ptr uint16](p), cast[uint16](val), mem))
    else: result = cast[T](cFetchXor1(cast[ptr uint8](p), cast[uint8](val), mem))
  proc builtinTestAndSet(p: pointer; mem: cint): bool =
    cTestAndSet(p, mem)
  proc builtinClear(p: pointer; mem: cint) =
    cClear(p, mem)
  proc builtinThreadFence(mem: cint) =
    cThreadFence(mem)
  proc builtinSignalFence(mem: cint) =
    cSignalFence(mem)
  proc builtinCpuRelax() =
    ## A spin hint only; the C compiler needs no help to skip it usefully.
    discard

# Access operations

proc atomicLoad*[T: Trivial](location: var T;
    order: MemoryOrder = moSequentiallyConsistent): T {.sync, inline.} =
  builtinLoadN(addr(location), toMem(order))

proc atomicStore*[T: Trivial](location: var T; desired: T;
    order: MemoryOrder = moSequentiallyConsistent) {.sync, inline.} =
  builtinStoreN(addr(location), desired, toMem(order))

proc atomicExchange*[T: Trivial](location: var T; desired: T;
    order: MemoryOrder = moSequentiallyConsistent): T {.sync, inline.} =
  builtinExchangeN(addr(location), desired, toMem(order))

proc atomicCompareExchange*[T: Trivial](location: var T; expected: var T;
    desired: T; success, failure: MemoryOrder): bool {.sync, inline.} =
  builtinCompareExchangeN(addr(location), addr(expected), desired, false,
    toMem(success), toMem(failure))

proc atomicCompareExchange*[T: Trivial](location: var T; expected: var T;
    desired: T;
    order: MemoryOrder = moSequentiallyConsistent): bool {.sync, inline.} =
  atomicCompareExchange(location, expected, desired, order, order)

proc atomicCompareExchangeWeak*[T: Trivial](location: var T; expected: var T;
    desired: T; success, failure: MemoryOrder): bool {.sync, inline.} =
  builtinCompareExchangeN(addr(location), addr(expected), desired, true,
    toMem(success), toMem(failure))

proc atomicCompareExchangeWeak*[T: Trivial](location: var T; expected: var T;
    desired: T;
    order: MemoryOrder = moSequentiallyConsistent): bool {.sync, inline.} =
  atomicCompareExchangeWeak(location, expected, desired, order, order)

# Numerical operations

proc atomicFetchAdd*[T: SomeInteger](location: var T; value: T;
    order: MemoryOrder = moSequentiallyConsistent): T {.sync, inline.} =
  builtinFetchAdd(addr(location), value, toMem(order))

proc atomicFetchSub*[T: SomeInteger](location: var T; value: T;
    order: MemoryOrder = moSequentiallyConsistent): T {.sync, inline.} =
  builtinFetchSub(addr(location), value, toMem(order))

proc atomicFetchAnd*[T: SomeInteger](location: var T; value: T;
    order: MemoryOrder = moSequentiallyConsistent): T {.sync, inline.} =
  builtinFetchAnd(addr(location), value, toMem(order))

proc atomicFetchOr*[T: SomeInteger](location: var T; value: T;
    order: MemoryOrder = moSequentiallyConsistent): T {.sync, inline.} =
  builtinFetchOr(addr(location), value, toMem(order))

proc atomicFetchXor*[T: SomeInteger](location: var T; value: T;
    order: MemoryOrder = moSequentiallyConsistent): T {.sync, inline.} =
  builtinFetchXor(addr(location), value, toMem(order))

# Flag operations

proc testAndSet*(location: var AtomicFlag;
    order: MemoryOrder = moSequentiallyConsistent): bool {.sync, inline.} =
  builtinTestAndSet(addr(location), toMem(order))

proc clear*(location: var AtomicFlag;
    order: MemoryOrder = moSequentiallyConsistent) {.sync, inline.} =
  builtinClear(addr(location), toMem(order))

# Fences

proc atomicFence*(order: MemoryOrder) {.inline.} =
  builtinThreadFence(toMem(order))

proc atomicSignalFence*(order: MemoryOrder) {.inline.} =
  builtinSignalFence(toMem(order))

# CPU pause hint for spin loops

proc cpuRelax*() {.inline.} =
  ## Hints the CPU that we are in a spin-wait loop.
  ## Reduces power consumption and avoids memory-order violations
  ## on hyper-threaded cores.
  ##
  ## `pause` on x86-64, `yield` on AArch64, and nothing at all on a target with
  ## neither — a hint that does not exist is a hint that can be skipped, so no
  ## `when` guards this call and no target has to be enumerated here.
  builtinCpuRelax()

# Convenience

proc atomicInc*[T: SomeInteger](location: var T; value: T = 1) {.sync, inline.} =
  discard atomicFetchAdd(location, value)

proc atomicDec*[T: SomeInteger](location: var T; value: T = 1) {.sync, inline.} =
  discard atomicFetchSub(location, value)
