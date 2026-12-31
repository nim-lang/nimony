## Powers of five in 128 bits and the 64x64 multiplication to go with them, for
## reading (`std/private/dec2flt`) and writing (`system/formatfloat`) floats.
##
## `system` cannot import a module, and must not export this, so both of them
## `include` the file. A program that does both has the 724 bytes twice.

func fullMulPortable(a, b: uint64; hi: var uint64): uint64 =
  ## The 128-bit product a*b: returns the low word, stores the high one.
  let aLo = a and 0xFFFFFFFF'u64
  let aHi = a shr 32
  let bLo = b and 0xFFFFFFFF'u64
  let bHi = b shr 32
  let b00 = aLo * bLo
  let b01 = aLo * bHi
  let b10 = aHi * bLo
  let b11 = aHi * bHi
  let mid1 = b10 + (b00 shr 32)
  let mid2 = b01 + (mid1 and 0xFFFFFFFF'u64)
  hi = b11 + (mid1 shr 32) + (mid2 shr 32)
  result = (b00 and 0xFFFFFFFF'u64) or (mid2 shl 32)

# On the native backend one `mul` replaces the four 32-bit products. x86-64
# only, as in `std/crypto`: AArch64's `.assembler` mode does not lower
# `mul3`/`umulh` yet.
when defined(nimNativeBackend) and defined(amd64):
  type MulWords = ptr UncheckedArray[uint64]

  proc mulq(lo: var uint64; hi: var uint64; s: uint64) {.instruction: "mul".}

  proc fullMulAsm(a {.register: "rdi".}: uint64; b {.register: "rsi".}: uint64;
                  hiOut {.register: "rdx".}: MulWords): uint64 {.assembler.} =
    var dst {.register: "rcx".}: MulWords
    var lo {.register: "rax".}: uint64
    dst = hiOut                  # `mul` overwrites rdx
    var hi {.register: "rdx".}: uint64
    lo = a
    mulq(lo, hi, b)              # rdx:rax = rax * b
    dst[0] = hi
    result = lo

  func fullMul(a, b: uint64; hi: var uint64): uint64 {.inline.} =
    {.cast(noSideEffect).}:
      result = fullMulAsm(a, b, cast[MulWords](addr hi))
elif sizeof(int) == 8 and (defined(gcc) or defined(clang)) and
    not defined(nimNativeBackend) and not defined(nimLlvmBackend):
  # GCC does not turn the portable version into one `mul`. The LLVM backend drops
  # an `emit` of C without an error, so it must not get here.
  func fullMul(a, b: uint64; hi: var uint64): uint64 {.inline.} =
    result = 0'u64
    {.cast(noSideEffect).}:
      {.emit: ["{ unsigned __int128 p_ = (unsigned __int128)", a, " * ", b,
        "; ", result, " = (unsigned long long)p_; ", hi,
        " = (unsigned long long)(p_ >> 64); }"].}
else:
  func fullMul(a, b: uint64; hi: var uint64): uint64 {.inline.} =
    result = fullMulPortable(a, b, hi)

# ── powers of five ────────────────────────────────────────────────────────
#
# Reading and writing floats needs 5^q in 128 bits for every q in -342..326,
# which is 10 KB as a table. 5^q = 5^(28k) * 5^r takes 724 bytes. The coarse
# powers keep 160 bits, 32 more than the result, and with those the product
# truncates to exactly the 128 bits of the full table, for every q in
# MinPow5..MaxPow5. That was checked with exact integers: it is a property of
# these numbers, not of the method, and coarse powers of 128 bits get over a
# third of them wrong by a unit or two. `tformatfloat` pins all of them.

const
  MinPow5 = -364
  MaxPow5 = 335
  # floor(5^r * 2^s), top bit set, for r in 0..27 (exact)
  Pow5Small: array[28, uint64] = [
    0x8000000000000000'u64, 0xA000000000000000'u64, 0xC800000000000000'u64,
    0xFA00000000000000'u64, 0x9C40000000000000'u64, 0xC350000000000000'u64,
    0xF424000000000000'u64, 0x9896800000000000'u64, 0xBEBC200000000000'u64,
    0xEE6B280000000000'u64, 0x9502F90000000000'u64, 0xBA43B74000000000'u64,
    0xE8D4A51000000000'u64, 0x9184E72A00000000'u64, 0xB5E620F480000000'u64,
    0xE35FA931A0000000'u64, 0x8E1BC9BF04000000'u64, 0xB1A2BC2EC5000000'u64,
    0xDE0B6B3A76400000'u64, 0x8AC7230489E80000'u64, 0xAD78EBC5AC620000'u64,
    0xD8D726B7177A8000'u64, 0x878678326EAC9000'u64, 0xA968163F0A57B400'u64,
    0xD3C21BCECCEDA100'u64, 0x84595161401484A0'u64, 0xA56FA5B99019A5C8'u64,
    0xCECB8F27F4200F3A'u64]
  # floor(5^(28k) * 2^s), top bit set, for k in -13..11: 160 bits in three words
  Pow5Hi: array[25, uint64] = [
    0xE1AFA13AFBD14D6D'u64, 0xE3E27A444D8D98B7'u64, 0xE61ACF033D1A45DF'u64,
    0xE858AD248F5C22C9'u64, 0xEA9C227723EE8BCB'u64, 0xECE53CEC4A314EBD'u64,
    0xEF340A98172AACE4'u64, 0xF18899B1BC3F8CA1'u64, 0xF3E2F893DEC3F126'u64,
    0xF64335BCF065D37D'u64, 0xF8A95FCF88747D94'u64, 0xFB158592BE068D2E'u64,
    0xFD87B5F28300CA0D'u64, 0x8000000000000000'u64, 0x813F3978F8940984'u64,
    0x82818F1281ED449F'u64, 0x83C7088E1AAB65DB'u64, 0x850FADC09923329E'u64,
    0x865B86925B9BC5C2'u64, 0x87AA9AFF79042286'u64, 0x88FCF317F22241E2'u64,
    0x8A5296FFE33CC92F'u64, 0x8BAB8EEFB6409C1A'u64, 0x8D07E33455637EB2'u64,
    0x8E679C2F5E44FF8F'u64]
  Pow5Mid: array[25, uint64] = [
    0x82189C09A3A1EC21'u64, 0xFD1B1B2308169B25'u64, 0x6FB92487298E33BD'u64,
    0xD1B3400F8F9CFF68'u64, 0x465E15A979C1CADC'u64, 0xA4F8BF5635246428'u64,
    0x86FB897116C87C34'u64, 0xDC44E6C3CB279AC1'u64, 0x5A89DBA3C3EFCCFA'u64,
    0x4D4617B5FF4A16D5'u64, 0x75A44C6397CE912A'u64, 0xEED6E2F0F0D56712'u64,
    0x8BCA9D6E188853FC'u64, 0x0000000000000000'u64, 0x4000000000000000'u64,
    0xBFF8F10E7A8921A4'u64, 0x792667C6DA79E0FA'u64, 0x03E2CF6BC604DDB0'u64,
    0x0B8A2392BA45A9B2'u64, 0x90FB44D2F05D0842'u64, 0x441FECE3BDF81F03'u64,
    0x82BD6B70D99AAA6F'u64, 0x1AD089B6C2F7548E'u64, 0xDB0B487B6423E1E8'u64,
    0x570F09EAA7EA7648'u64]
  Pow5Lo: array[25, uint32] = [
    0x7A435162'u32, 0x363B1F2C'u32, 0xADD7728C'u32, 0xF910F9F6'u32, 0x0A0CE827'u32,
    0x4609AC5C'u32, 0x9C39C1DA'u32, 0xF80F3617'u32, 0xD8ECB586'u32, 0xAA09501D'u32,
    0x33CCA6C0'u32, 0xAC2E4F16'u32, 0x76DCB600'u32, 0x00000000'u32, 0x00000000'u32,
    0x20000000'u32, 0x0861D3EE'u32, 0x74A7EF01'u32, 0x5C6658D4'u32, 0xFB118FC9'u32,
    0x12F27492'u32, 0xBC10C5C5'u32, 0x25C7B885'u32, 0x7EC63730'u32, 0x5961DB50'u32]

func pow5Normalize(hi, mid: var uint64; low: uint64) {.inline.} =
  ## The product of two numbers with the top bit set may lack it: then double.
  when sizeof(int) == 8:
    # No branch: it would be a coin toss, and these CPUs pay for a wrong guess.
    let short = (hi shr 63) - 1'u64   # all ones if the top bit is clear
    hi = hi + (hi and short) + ((mid shr 63) and short)
    mid = mid + (mid and short) + ((low shr 63) and short)
  else:
    if (hi shr 63) == 0'u64:
      hi = (hi shl 1) or (mid shr 63)
      mid = (mid shl 1) or (low shr 63)

func pow5Start(q: int; hi, mid: var uint64) {.
    requires: MinPow5 <= q and q <= MaxPow5.} =
  ## The first term of 5^q, not normalized. For q in 0..27 it is all of it.
  let i = uint32(q - MinPow5)
  let k = int(i div 28'u32)
  let r = int(i mod 28'u32)
  {.assume: 0 <= k and k < 25 and 0 <= r and r < 28.}
  mid = fullMul(Pow5Hi[k], Pow5Small[r], hi)

func pow5Finish(q: int; hi, mid: var uint64) {.
    requires: MinPow5 <= q and q <= MaxPow5.} =
  ## Turns the first term into floor(5^q * 2^s) with the top bit set.
  let i = uint32(q - MinPow5)
  let k = int(i div 28'u32)
  let r = int(i mod 28'u32)
  {.assume: 0 <= k and k < 25 and 0 <= r and r < 28.}
  let s = Pow5Small[r]
  let c = uint64(Pow5Lo[k])
  let rest = c * (s shr 32) + ((c * (s and 0xFFFFFFFF'u64)) shr 32)
  var carry = 0'u64
  var low = fullMul(Pow5Mid[k], s, carry)
  low = low + rest
  if low < rest: carry = carry + 1'u64    # cannot wrap: carry <= 2^64 - 2
  mid = mid + carry
  if mid < carry: hi = hi + 1'u64
  pow5Normalize(hi, mid, low)

func pow5(q: int; hi, lo: var uint64) {.
    requires: MinPow5 <= q and q <= MaxPow5.} =
  ## floor(5^q * 2^s) with the top bit set.
  if 0 <= q and q <= 27:
    # Exact. Writing a float between about 1e-9 and 1e7 needs one of these.
    hi = Pow5Small[q]
    lo = 0'u64
  else:
    pow5Start(q, hi, lo)
    pow5Finish(q, hi, lo)
