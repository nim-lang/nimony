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

# The operations themselves are defined once, in
# `system/atomintrin` (the same layer the allocator and ARC use);
# this module adapts them to `MemoryOrder` and adds the fetch*
# spellings and the flag pair on top.

proc builtinLoadN[T: Trivial](p: ptr T; mem: cint): T {.inline.} =
  atomicLoadN(p, cast[AtomMemModel](mem))
proc builtinStoreN[T: Trivial](p: ptr T; val: T; mem: cint) {.inline.} =
  atomicStoreN(p, val, cast[AtomMemModel](mem))
proc builtinExchangeN[T: Trivial](p: ptr T; val: T; mem: cint): T {.inline.} =
  atomicExchangeN(p, val, cast[AtomMemModel](mem))
proc builtinCompareExchangeN[T: Trivial](p: ptr T; expected: ptr T; desired: T;
    weak: bool; succ, fail: cint): bool {.inline.} =
  atomicCompareExchangeN(p, expected, desired, weak,
    cast[AtomMemModel](succ), cast[AtomMemModel](fail))
proc builtinFetchAdd[T: SomeInteger](p: ptr T; val: T; mem: cint): T {.inline.} =
  cast[T](cast[uint64](atomicAddFetch(p, val, cast[AtomMemModel](mem))) -
          cast[uint64](val))
proc builtinFetchSub[T: SomeInteger](p: ptr T; val: T; mem: cint): T {.inline.} =
  cast[T](cast[uint64](atomicSubFetch(p, val, cast[AtomMemModel](mem))) +
          cast[uint64](val))
proc builtinFetchAnd[T: SomeInteger](p: ptr T; val: T; mem: cint): T {.inline.} =
  var expected = atomicLoadN(p, cast[AtomMemModel](mem))
  while true:
    let desired = cast[T](cast[uint64](expected) and cast[uint64](val))
    if atomicCompareExchangeN(p, addr expected, desired, false,
        cast[AtomMemModel](mem), cast[AtomMemModel](mem)):
      return expected
proc builtinFetchOr[T: SomeInteger](p: ptr T; val: T; mem: cint): T {.inline.} =
  var expected = atomicLoadN(p, cast[AtomMemModel](mem))
  while true:
    let desired = cast[T](cast[uint64](expected) or cast[uint64](val))
    if atomicCompareExchangeN(p, addr expected, desired, false,
        cast[AtomMemModel](mem), cast[AtomMemModel](mem)):
      return expected
proc builtinFetchXor[T: SomeInteger](p: ptr T; val: T; mem: cint): T {.inline.} =
  var expected = atomicLoadN(p, cast[AtomMemModel](mem))
  while true:
    let desired = cast[T](cast[uint64](expected) xor cast[uint64](val))
    if atomicCompareExchangeN(p, addr expected, desired, false,
        cast[AtomMemModel](mem), cast[AtomMemModel](mem)):
      return expected

proc builtinTestAndSet(p: pointer; mem: cint): bool {.inline.} =
  var expected = 0'u8
  discard atomicCompareExchangeN(cast[ptr uint8](p), addr expected, 1'u8, false,
    cast[AtomMemModel](mem), cast[AtomMemModel](mem))
  result = expected != 0'u8
proc builtinClear(p: pointer; mem: cint) {.inline.} =
  var expected = cast[ptr uint8](p)[]
  while not atomicCompareExchangeN(cast[ptr uint8](p), addr expected, 0'u8, false,
      cast[AtomMemModel](mem), cast[AtomMemModel](mem)):
    discard

proc builtinThreadFence(mem: cint) {.inline.} =
  atomicThreadFenceN(cast[AtomMemModel](mem))
proc builtinSignalFence(mem: cint) {.inline.} =
  discard mem
  # A compiler barrier only; neither back end hoists memory accesses
  # across it to begin with.

proc builtinCpuRelax() {.inline.} =
  atomicSpinHint()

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
