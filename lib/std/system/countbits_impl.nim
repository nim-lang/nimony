# slightly modified from original countbits_impl

# C compiler defines seem to not be defined yet:
const useBuiltins = not defined(noIntrinsicsBitOpts)
# The native backend (`nimony n`) has no C compiler to hand a `__builtin_*` to:
# it takes the portable `Popcount` intrinsic row instead, which arkham lowers on
# every target it supports.
const useNativeIntrinsic = defined(nimNativeBackend) and useBuiltins
const useGCC_builtins = (defined(gcc) or defined(llvm_gcc) or
                         defined(clang)) and useBuiltins and not useNativeIntrinsic
const useICC_builtins = defined(icc) and useBuiltins
const useVCC_builtins = defined(vcc) and useBuiltins
const arch64 = true # sizeof(int) == 8

template countBitsImpl(n: uint32): int =
  # generic formula is from: https://graphics.stanford.edu/~seander/bithacks.html#CountBitsSetParallel
  var v = uint32(n)
  v = v - ((v shr 1) and 0x55555555'u32)
  v = (v and 0x33333333'u32) + ((v shr 2) and 0x33333333'u32)
  (((v + (v shr 4) and 0xF0F0F0F'u32) * 0x1010101'u32) shr 24).int

template countBitsImpl(n: uint64): int =
  # generic formula is from: https://graphics.stanford.edu/~seander/bithacks.html#CountBitsSetParallel
  var v = uint64(n)
  v = v - ((v shr 1) and 0x5555555555555555'u64)
  v = (v and 0x3333333333333333'u64) + ((v shr 2) and 0x3333333333333333'u64)
  v = (v + (v shr 4) and 0x0F0F0F0F0F0F0F0F'u64)
  ((v * 0x0101010101010101'u64) shr 56).int

# ── bit-operation definitions ─────────────────────────────────────────────
# The semantics of the portable bit operations live here, in Nim, once:
# `countBits32/64` below, `stringimpl`'s SWAR helpers, `std/bitops` and
# `std/endians` all build on these. Each operation takes its fast path
# from a pinned instruction where the target has one (selected by the
# target defines the driver sets: `nimNativeBackend` plus the CPU and
# asserted-extension names) and a software formula everywhere else, so
# no caller ever needs a `when` of its own. The counts are total:
# `clz(0)`/`ctz(0)` are the operand width, as every hardware form that
# defines the zero case agrees. Exported for `std/bitops` & friends:
# internal runtime API, like `copyMemIns`.

when defined(nimNativeBackend) and defined(amd64):
  func bsrIns(x: uint32): uint32 {.instruction: "bsr".}
  func bsrIns(x: uint64): uint64 {.instruction: "bsr".}
  func bsfIns(x: uint32): uint32 {.instruction: "bsf".}
  func bsfIns(x: uint64): uint64 {.instruction: "bsf".}
  func bswapPinnedIns(x: uint32): uint32 {.instruction: "bswap".}
  func bswapPinnedIns(x: uint64): uint64 {.instruction: "bswap".}
  when defined(popcnt):
    func popcntIns(x: uint32): uint32 {.instruction: "popcnt".}
    func popcntIns(x: uint64): uint64 {.instruction: "popcnt".}
when defined(nimNativeBackend) and defined(arm64):
  func vpopcntIns(x: uint32): uint32 {.instruction: "vpopcnt".}
  func vpopcntIns(x: uint64): uint64 {.instruction: "vpopcnt".}
  func clzIns(x: uint32): uint32 {.instruction: "clz".}
  func clzIns(x: uint64): uint64 {.instruction: "clz".}
  func rbitIns(x: uint32): uint32 {.instruction: "rbit".}
  func rbitIns(x: uint64): uint64 {.instruction: "rbit".}
  func revIns(x: uint32): uint32 {.instruction: "rev".}
  func revIns(x: uint64): uint64 {.instruction: "rev".}
when defined(nimNativeBackend) and defined(riscv32) and defined(zbb):
  func clzIns(x: uint32): uint32 {.instruction: "clz".}
  func ctzIns(x: uint32): uint32 {.instruction: "ctz".}
  func cpopIns(x: uint32): uint32 {.instruction: "cpop".}
  func revIns(x: uint32): uint32 {.instruction: "rev".}
when defined(nimNativeBackend) and defined(arm):
  # Cortex-M (ARMv7-M): `clz`/`rbit`/`rev` are baseline instructions.
  func clzIns(x: uint32): uint32 {.instruction: "clz".}
  func rbitIns(x: uint32): uint32 {.instruction: "rbit".}
  func revIns(x: uint32): uint32 {.instruction: "rev".}

func bitClz32*(x: uint32): int32 =
  ## Leading zero bits of `x`; 32 when `x == 0`.
  when defined(nimNativeBackend) and defined(amd64):
    if x == 0: 32'i32
    else: (31'u32 xor bsrIns(x)).int32
  elif defined(nimNativeBackend) and
       (defined(arm64) or (defined(riscv32) and defined(zbb)) or defined(arm)):
    clzIns(x).int32
  else:
    var v = x
    v = v or (v shr 1)
    v = v or (v shr 2)
    v = v or (v shr 4)
    v = v or (v shr 8)
    v = v or (v shr 16)
    countBitsImpl(not v).int32

func bitClz64*(x: uint64): int32 =
  ## Leading zero bits of `x`; 64 when `x == 0`.
  when defined(nimNativeBackend) and defined(arm64):
    clzIns(x).int32
  elif defined(nimNativeBackend) and defined(amd64):
    if x == 0: 64'i32
    else: (63'u64 xor bsrIns(x)).int32
  else:
    let hi = uint32(x shr 32)
    if hi != 0: bitClz32(hi)
    else: 32'i32 + bitClz32(uint32(x))

func bitCtz32*(x: uint32): int32 =
  ## Trailing zero bits of `x`; 32 when `x == 0`.
  when defined(nimNativeBackend) and defined(amd64):
    if x == 0: 32'i32
    else: bsfIns(x).int32
  elif defined(nimNativeBackend) and defined(riscv32) and defined(zbb):
    ctzIns(x).int32
  elif defined(nimNativeBackend) and (defined(arm64) or defined(arm)):
    clzIns(rbitIns(x)).int32
  else:
    if x == 0: 32'i32
    else: 31'i32 - bitClz32(x and (0'u32 - x))

func bitCtz64*(x: uint64): int32 =
  ## Trailing zero bits of `x`; 64 when `x == 0`.
  when defined(nimNativeBackend) and defined(arm64):
    clzIns(rbitIns(x)).int32
  elif defined(nimNativeBackend) and defined(amd64):
    if x == 0: 64'i32
    else: bsfIns(x).int32
  else:
    let lo = uint32(x)
    if lo != 0: bitCtz32(lo)
    else: 32'i32 + bitCtz32(uint32(x shr 32))

func popcountSw32(x: uint32): int =
  ## The generic SWAR sequence, scheduled in place (the shape the old
  ## emitter produced) rather than through the counting template. The
  ## final mask's parentheses are load-bearing: `and` binds looser than
  ## `+` here, exactly as in `countBitsImpl` above.
  var v = x
  v -= (v shr 1) and 0x55555555'u32
  v = (v and 0x33333333'u32) + ((v shr 2) and 0x33333333'u32)
  result = ((((v + (v shr 4) and 0xF0F0F0F'u32) * 0x01010101'u32) shr 24)).int

func popcountSw64(x: uint64): int =
  var v = x
  v -= (v shr 1) and 0x5555555555555555'u64
  v = (v and 0x3333333333333333'u64) + ((v shr 2) and 0x3333333333333333'u64)
  v = (v + (v shr 4) and 0x0F0F0F0F0F0F0F0F'u64)
  result = (((v * 0x0101010101010101'u64) shr 56)).int

func bitPopcount32*(x: uint32): int =
  ## Set bits of `x`, on the native backend's fast path where there is one.
  when defined(nimNativeBackend) and defined(amd64) and defined(popcnt):
    popcntIns(x).int
  elif defined(nimNativeBackend) and defined(arm64):
    vpopcntIns(x).int
  elif defined(nimNativeBackend) and defined(riscv32) and defined(zbb):
    cpopIns(x).int
  else:
    popcountSw32(x)

func bitPopcount64*(x: uint64): int =
  ## Set bits of `x`, on the native backend's fast path where there is one.
  when defined(nimNativeBackend) and defined(amd64) and defined(popcnt):
    popcntIns(x).int
  elif defined(nimNativeBackend) and defined(arm64):
    vpopcntIns(x).int
  elif defined(nimNativeBackend) and defined(riscv32) and defined(zbb):
    (cpopIns(uint32(x)) + cpopIns(uint32(x shr 32))).int
  else:
    popcountSw64(x)

func bitBswap16*(x: uint16): uint16 =
  (x shl 8) or (x shr 8)

func bitBswap32*(x: uint32): uint32 =
  when defined(nimNativeBackend) and defined(amd64):
    bswapPinnedIns(x)
  elif defined(nimNativeBackend) and
       (defined(arm64) or (defined(riscv32) and defined(zbb)) or defined(arm)):
    revIns(x)
  else:
    let y = ((x and 0x00FF00FF'u32) shl 8) or ((x shr 8) and 0x00FF00FF'u32)
    (y shl 16) or (y shr 16)

func bitBswap64*(x: uint64): uint64 =
  when defined(nimNativeBackend) and defined(amd64):
    bswapPinnedIns(x)
  elif defined(nimNativeBackend) and defined(arm64):
    revIns(x)
  else:
    let lo = bitBswap32(uint32(x))
    let hi = bitBswap32(uint32(x shr 32))
    (uint64(lo) shl 32) or uint64(hi)


when useGCC_builtins:
  # Returns the number of set 1-bits in value.
  func builtin_popcount(x: cuint): cint {.importc: "__builtin_popcount", nodecl.}
  func builtin_popcountll(x: culonglong): cint {.
      importc: "__builtin_popcountll", nodecl.}

elif useVCC_builtins:
  # Counts the number of one bits (population count) in a 16-, 32-, or 64-byte unsigned integer.
  func builtin_popcnt16(a2: uint16): uint16 {.
      importc: "__popcnt16", header: "<intrin.h>".}
  func builtin_popcnt32(a2: uint32): uint32 {.
      importc: "__popcnt", header: "<intrin.h>".}
  func builtin_popcnt64(a2: uint64): uint64 {.
      importc: "__popcnt64", header: "<intrin.h>".}

elif useICC_builtins:
  # Intel compiler intrinsics: http://fulla.fnal.gov/intel/compiler_c/main_cls/intref_cls/common/intref_allia_misc.htm
  # see also: https://software.intel.com/en-us/node/523362
  # Count the number of bits set to 1 in an integer a, and return that count in dst.
  func builtin_popcnt32(a: cint): cint {.
      importc: "_popcnt", header: "<immintrin.h>".}
  func builtin_popcnt64(a: uint64): cint {.
      importc: "_popcnt64", header: "<immintrin.h>".}

func countBits32*(x: uint32): int {.inline.} =
  when useNativeIntrinsic:
    result = bitPopcount32(x)
  elif useGCC_builtins:
    result = builtin_popcount(x.cuint).int
  elif useVCC_builtins:
    result = builtin_popcnt32(x.uint32).int
  elif useICC_builtins:
    result = builtin_popcnt32(x.cint).int
  else:
    result = countBitsImpl(x.uint32)

func countBits64*(x: uint64): int {.inline.} =
  when useNativeIntrinsic:
    result = bitPopcount64(x)
  elif useGCC_builtins:
    result = builtin_popcountll(x.culonglong).int
  elif useVCC_builtins:
    when arch64: result = builtin_popcnt64(x.uint64).int
    else: result = builtin_popcnt32((x.uint64 and 0xFFFFFFFF'u64).uint32).int +
                    builtin_popcnt32((x.uint64 shr 32'u64).uint32).int
  elif useICC_builtins:
    when arch64: result = builtin_popcnt64(x.uint64).int
    else: result = builtin_popcnt32((x.uint64 and 0xFFFFFFFF'u64).cint).int +
                    builtin_popcnt32((x.uint64 shr 32'u64).cint).int
  else:
    result = countBitsImpl(x.uint64)
