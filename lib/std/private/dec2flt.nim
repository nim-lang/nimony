## Correctly rounded decimal → IEEE-754 binary32/binary64 conversion.
##
## The scanner is a port of Rust's `core::num::dec2flt`
## (`library/core/src/num/imp/dec2flt`); the conversion implements Daniel
## Lemire, "Number Parsing at a Gigabyte per Second"
## (<https://arxiv.org/abs/2101.11408>). It needs no libc: no `strtod`, no
## floating-point environment, nothing but 64-bit integer arithmetic and, on the
## fast path, one correctly rounded float multiply or divide.
##
## The text is read once into a `Number`, `mantissa * 10^exponent` with the
## first 19 significant digits, and then:
##
## 1. Clinger's fast path: mantissa and power of ten are both exact floats, so
##    a single IEEE multiply/divide rounds exactly once.
## 2. Eisel–Lemire: multiply the normalized mantissa by a 128-bit truncated
##    power of five and read the result off the top bits. For up to 19 digits
##    this always decides the rounding (Noble Mushtak and Daniel Lemire, "Fast
##    Number Parsing Without Fallback", <https://arxiv.org/abs/2212.06644>).
## 3. With more digits the value lies between `mantissa` and `mantissa + 1`. If
##    those round differently, the text is compared exactly with the midpoint of
##    the two floats.
##
## Unlike Rust's parser, which only accepts a whole string, these are *prefix*
## readers in the `parseutils` style: they return how many characters form the
## number (0 if none).

{.feature: "staticContracts".}

type
  FloatFormat = object
    ## The IEEE-754 parameters the shared integer core needs.
    sigBits: int            ## explicit significand bits
    expMin: int             ## exponent of the smallest normal value
    infinitePower: int      ## biased exponent field of infinity
    minExpRoundToEven: int  ## decimal exponents where Eisel–Lemire can see
    maxExpRoundToEven: int  ## an exact tie (5^|q| fits in 64 bits)
    smallestPowerOfTen: int ## below this the value rounds to zero
    largestPowerOfTen: int  ## above this the value rounds to infinity

  Number = object
    ## The scanned text: value = mantissa * 10^exponent.
    mantissa: uint64      ## the first 19 significant digits
    exponent: int
    negative: bool
    manyDigits: bool      ## a nonzero digit past the 19th was dropped
    digitsStart: int      ## [digitsStart, digitsEnd) is the digit text,
    digitsEnd: int        ## with its '.' and '_'s, for the slow path
    explicitExp: int      ## the `e` part alone, saturated

const
  MaxMantissaDigits = 19
  ExpSaturation = 0x10000
    ## Explicit exponents stop growing here: anything this large is already
    ## zero or infinity whatever the digits say.
  F32 = FloatFormat(sigBits: 23, expMin: -126, infinitePower: 0xFF,
    minExpRoundToEven: -17, maxExpRoundToEven: 10,
    smallestPowerOfTen: -65, largestPowerOfTen: 38)
  F64 = FloatFormat(sigBits: 52, expMin: -1022, infinitePower: 0x7FF,
    minExpRoundToEven: -4, maxExpRoundToEven: 23,
    smallestPowerOfTen: -342, largestPowerOfTen: 308)

# ── scanning ──────────────────────────────────────────────────────────────

template isDigit(c: char): bool = c >= '0' and c <= '9'

func takeSignificant(s: openArray[char]; digitsStart, digitsEnd: int):
    tuple[mantissa: uint64, exponent: int, manyDigits: bool] =
  ## More than 19 significant digits: keep the first 19, as Rust's parser
  ## re-reads them. The digit text holds digits, `_`s and at most one `.`.
  var mantissa = 0'u64
  var taken = 0
  var exponent = 0
  var many = false
  var seen = false
  var inFraction = false
  let start = max(digitsStart, 0)
  let stop = min(digitsEnd, s.len)
  for k in start ..< stop:
    let c = s[k]
    if c == '.':
      inFraction = true
    elif c != '_':
      let d = uint64(ord(c) - ord('0'))
      if seen or d != 0'u64:
        seen = true
        if taken < MaxMantissaDigits:
          mantissa = mantissa * 10'u64 + d
          inc taken
          if inFraction: dec exponent
        else:
          if not inFraction: inc exponent
          if d != 0'u64: many = true
      elif inFraction:
        dec exponent              # a leading zero after the point
  result = (mantissa: mantissa, exponent: exponent, manyDigits: many)

func readDigits(s: openArray[char]; start: int; mantissa: var uint64;
                count: var int): int {.
    requires: 0 <= start, ensures: 0 <= result.} =
  ## Reads a run of digits from `start` into `mantissa` (wrapping past 19 of
  ## them; the caller re-reads those), adds their number to `count` and
  ## returns where the run ends. Underscores after a digit are allowed and
  ## ignored, as in Nim's literals.
  var i = start
  while i < s.len and isDigit(s[i]):
    mantissa = mantissa * 10'u64 + uint64(ord(s[i]) - ord('0'))
    inc count
    inc i
    while i < s.len and s[i] == '_': inc i
  result = i

func scanNumber(s: openArray[char]; n: var Number): int =
  ## `[sign] digits ['.' [digits]] [('e'|'E') [sign] digits]`, or
  ## `[sign] '.' digits ...`, in one pass without per-digit bookkeeping, as
  ## Rust's `parse_partial_number`. Returns the length, 0 if there are no
  ## digits. An `e` without digits after it is not part of the number.
  var i = 0
  if i < s.len and (s[i] == '-' or s[i] == '+'):
    n.negative = s[i] == '-'
    inc i
  n.digitsStart = i
  var mantissa = 0'u64
  var digits = 0
  i = readDigits(s, i, mantissa, digits)
  var fraction = 0
  if i < s.len and s[i] == '.':
    inc i
    i = readDigits(s, i, mantissa, fraction)
    digits = digits + fraction
  n.digitsEnd = i
  if digits == 0:
    result = 0
  else:
    result = i
    var exponent = 0
    if i < s.len and (s[i] == 'e' or s[i] == 'E'):
      var j = i + 1
      var negative = false
      if j < s.len and (s[j] == '+' or s[j] == '-'):
        negative = s[j] == '-'
        inc j
      if j < s.len and isDigit(s[j]):
        while j < s.len and isDigit(s[j]):
          if exponent < ExpSaturation: exponent = exponent * 10 + (ord(s[j]) - ord('0'))
          inc j
          while j < s.len and s[j] == '_': inc j
        if negative: exponent = -exponent
        result = j
    n.explicitExp = exponent      # 0 unless an exponent was read
    if digits > MaxMantissaDigits:
      # Leading zeros are not significant: the wrapped-around accumulation
      # above is still exact if at most 19 digits follow them.
      let start = max(n.digitsStart, 0)
      let stop = min(n.digitsEnd, s.len)
      var k = start
      while k < stop and (s[k] == '0' or s[k] == '.' or s[k] == '_'):
        if s[k] == '0': dec digits
        inc k
    if digits <= MaxMantissaDigits:
      n.mantissa = mantissa
      n.exponent = n.explicitExp - fraction
    else:
      let taken = takeSignificant(s, n.digitsStart, n.digitsEnd)
      n.mantissa = taken.mantissa
      n.manyDigits = taken.manyDigits
      n.exponent = taken.exponent + n.explicitExp

func matchesIgnoreCase(s: openArray[char]; i: int; word: string): bool {.
    requires: i >= 0.} =
  result = i + word.len <= s.len
  for k in 0 ..< word.len:
    if result:
      let at = i + k
      {.assume: 0 <= at and at < s.len.}  # `i + word.len <= s.len` holds while `result` does
      let c = s[at]
      let lower = if c >= 'A' and c <= 'Z': chr(ord(c) + (ord('a') - ord('A'))) else: c
      if lower != word[k]: result = false

func scanSpecial(s: openArray[char]; isNan, negative: var bool): int =
  ## `[sign] (nan | inf | infinity)`, case-insensitive, not followed by an
  ## identifier character. Returns the length, or 0.
  const IdentChars = {'a'..'z', 'A'..'Z', '0'..'9', '_'}
  var i = 0
  if i < s.len and (s[i] == '+' or s[i] == '-'):
    negative = s[i] == '-'
    inc i
  var len = 0
  if matchesIgnoreCase(s, i, "nan"):
    isNan = true
    len = 3
  elif matchesIgnoreCase(s, i, "infinity"):
    len = 8
  elif matchesIgnoreCase(s, i, "inf"):
    len = 3
  let after = i + len
  {.assume: 0 <= after.}
  if len > 0 and (after >= s.len or s[after] notin IdentChars):
    result = i + len
  else:
    result = 0

# ── wide multiplication ───────────────────────────────────────────────────

func clz64(x: uint64): int32 {.intrinsic: "Clz".}

func leadingZeros(x: uint64): int =
  ## For x != 0 (the portable `Clz` intrinsic is undefined at 0).
  result = int(clz64(x))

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
  type Words = ptr UncheckedArray[uint64]

  proc mulq(lo: var uint64; hi: var uint64; s: uint64) {.instruction: "mul".}

  proc fullMulAsm(a {.register: "rdi".}: uint64; b {.register: "rsi".}: uint64;
                  hiOut {.register: "rdx".}: Words): uint64 {.assembler.} =
    var dst {.register: "rcx".}: Words
    var lo {.register: "rax".}: uint64
    dst = hiOut                  # `mul` overwrites rdx
    var hi {.register: "rdx".}: uint64
    lo = a
    mulq(lo, hi, b)              # rdx:rax = rax * b
    dst[0] = hi
    result = lo

  func fullMul(a, b: uint64; hi: var uint64): uint64 {.inline.} =
    {.cast(noSideEffect).}:
      result = fullMulAsm(a, b, cast[Words](addr hi))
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
# Eisel–Lemire needs 5^q in 128 bits for every q in -342..308, which is 10 KB as
# a table. 5^q = 5^(28k) * 5^r takes 724 bytes. The coarse powers keep 160 bits,
# 32 more than the result, and with those the product truncates to exactly the
# 128 bits of the full table, for every q in MinPow5..MaxPow5. That was checked
# with exact integers: it is a property of these numbers, not of the method,
# and coarse powers of 128 bits get over a third of them wrong by a unit or
# two. `tparsefloat` reads a number with every q.

const
  MinPow5 = -364
  MaxPow5 = 335
  # floor(5^r * 2^s), top bit set, for r in 0..27 (exact)
  Small: array[28, uint64] = [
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
  CoarseHi: array[25, uint64] = [
    0xE1AFA13AFBD14D6D'u64, 0xE3E27A444D8D98B7'u64, 0xE61ACF033D1A45DF'u64,
    0xE858AD248F5C22C9'u64, 0xEA9C227723EE8BCB'u64, 0xECE53CEC4A314EBD'u64,
    0xEF340A98172AACE4'u64, 0xF18899B1BC3F8CA1'u64, 0xF3E2F893DEC3F126'u64,
    0xF64335BCF065D37D'u64, 0xF8A95FCF88747D94'u64, 0xFB158592BE068D2E'u64,
    0xFD87B5F28300CA0D'u64, 0x8000000000000000'u64, 0x813F3978F8940984'u64,
    0x82818F1281ED449F'u64, 0x83C7088E1AAB65DB'u64, 0x850FADC09923329E'u64,
    0x865B86925B9BC5C2'u64, 0x87AA9AFF79042286'u64, 0x88FCF317F22241E2'u64,
    0x8A5296FFE33CC92F'u64, 0x8BAB8EEFB6409C1A'u64, 0x8D07E33455637EB2'u64,
    0x8E679C2F5E44FF8F'u64]
  CoarseMid: array[25, uint64] = [
    0x82189C09A3A1EC21'u64, 0xFD1B1B2308169B25'u64, 0x6FB92487298E33BD'u64,
    0xD1B3400F8F9CFF68'u64, 0x465E15A979C1CADC'u64, 0xA4F8BF5635246428'u64,
    0x86FB897116C87C34'u64, 0xDC44E6C3CB279AC1'u64, 0x5A89DBA3C3EFCCFA'u64,
    0x4D4617B5FF4A16D5'u64, 0x75A44C6397CE912A'u64, 0xEED6E2F0F0D56712'u64,
    0x8BCA9D6E188853FC'u64, 0x0000000000000000'u64, 0x4000000000000000'u64,
    0xBFF8F10E7A8921A4'u64, 0x792667C6DA79E0FA'u64, 0x03E2CF6BC604DDB0'u64,
    0x0B8A2392BA45A9B2'u64, 0x90FB44D2F05D0842'u64, 0x441FECE3BDF81F03'u64,
    0x82BD6B70D99AAA6F'u64, 0x1AD089B6C2F7548E'u64, 0xDB0B487B6423E1E8'u64,
    0x570F09EAA7EA7648'u64]
  CoarseLo: array[25, uint32] = [
    0x7A435162'u32, 0x363B1F2C'u32, 0xADD7728C'u32, 0xF910F9F6'u32, 0x0A0CE827'u32,
    0x4609AC5C'u32, 0x9C39C1DA'u32, 0xF80F3617'u32, 0xD8ECB586'u32, 0xAA09501D'u32,
    0x33CCA6C0'u32, 0xAC2E4F16'u32, 0x76DCB600'u32, 0x00000000'u32, 0x00000000'u32,
    0x20000000'u32, 0x0861D3EE'u32, 0x74A7EF01'u32, 0x5C6658D4'u32, 0xFB118FC9'u32,
    0x12F27492'u32, 0xBC10C5C5'u32, 0x25C7B885'u32, 0x7EC63730'u32, 0x5961DB50'u32]

func normalize(hi, mid: var uint64; low: uint64) {.inline.} =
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
  mid = fullMul(CoarseHi[k], Small[r], hi)

func pow5Finish(q: int; hi, mid: var uint64) {.
    requires: MinPow5 <= q and q <= MaxPow5.} =
  ## Turns the first term into floor(5^q * 2^s) with the top bit set.
  let i = uint32(q - MinPow5)
  let k = int(i div 28'u32)
  let r = int(i mod 28'u32)
  {.assume: 0 <= k and k < 25 and 0 <= r and r < 28.}
  let s = Small[r]
  let c = uint64(CoarseLo[k])
  let rest = c * (s shr 32) + ((c * (s and 0xFFFFFFFF'u64)) shr 32)
  var carry = 0'u64
  var low = fullMul(CoarseMid[k], s, carry)
  low = low + rest
  if low < rest: carry = carry + 1'u64    # cannot wrap: carry <= 2^64 - 2
  mid = mid + carry
  if mid < carry: hi = hi + 1'u64
  normalize(hi, mid, low)

# ── Eisel–Lemire ──────────────────────────────────────────────────────────

func roundProduct(hi, lo: uint64; lz, q: int; f: FloatFormat): uint64 =
  ## The bits of the float nearest to `hi:lo`: 5^q, normalized, times a mantissa
  ## shifted left by `lz`.
  let upperbit = int(hi shr 63)
  let drop = upperbit + 61 - f.sigBits
  var m = hi shr drop                 # one bit more than the significand
  # ⌊q * log2(10)⌋ as ⌊q * 217706 / 2^16⌋ is exact over the whole range
  var p = int(ashr(int64(q) * 217706'i64, 16)) + 64 + upperbit - lz - f.expMin
  if p <= 0:
    # Subnormal (or zero): shift the extra bits out, then round to even.
    if p <= -63: return 0'u64
    m = m shr (1 - p)
    p = 1
  elif lo <= 1'u64 and q >= f.minExpRoundToEven and
      q <= f.maxExpRoundToEven and (m and 3'u64) == 1'u64 and
      (m shl drop) == hi:
    # An exact tie between two floats is only visible when the product is
    # exact (5^q fits in 64 bits) and nothing below the round bit is set;
    # clearing the round bit then rounds down to even instead of up.
    m = m and not 1'u64
  m = (m + (m and 1'u64)) shr 1
  # The hidden bit adds 1 to the exponent field, a rounding carry 1 more.
  result = m + (uint64(p - 1) shl f.sigBits)
  let infinity = uint64(f.infinitePower) shl f.sigBits
  if result > infinity: result = infinity

func scaleToBits(w: uint64; q: int; powHi, powLo: uint64; f: FloatFormat): uint64 =
  ## The bits of w * 10^q, correctly rounded, for 0 < w <= 10^19 and q in the
  ## format's range. `powHi:powLo` is 5^q.
  let lz = leadingZeros(w)
  var hi = 0'u64
  var lo = fullMul(w shl lz, powHi, hi)
  let mask = 0xFFFFFFFFFFFFFFFF'u64 shr (f.sigBits + 3)
  if (hi and mask) == mask:
    # The low word of the power decides whether the bits we need change.
    var carry = 0'u64
    discard fullMul(w shl lz, powLo, carry)
    lo = lo + carry
    if lo < carry: hi = hi + 1'u64
  result = roundProduct(hi, lo, lz, q, f)

# ── the slow path: compare the text with the midpoint of two floats ───────

type Big = array[25, uint32]
  ## Little-endian. 797 bits is the most `aboveMidpoint` needs.

func mulSmall(x: var Big; m: uint32) =
  var carry = 0'u64
  for i in 0 ..< x.len:
    carry = carry + uint64(x[i]) * uint64(m)
    x[i] = uint32(carry and 0xFFFFFFFF'u64)
    carry = carry shr 32

func scale(x: var Big; fives, twos: int) =
  ## x = x * 5^fives * 2^twos
  var n = fives
  while n >= 13:
    mulSmall(x, 1220703125'u32)
    n = n - 13
  while n > 0:
    mulSmall(x, 5'u32)
    dec n
  n = twos
  while n >= 31:
    mulSmall(x, 0x80000000'u32)
    n = n - 31
  if n > 0: mulSmall(x, 1'u32 shl n)

func aboveMidpoint(s: openArray[char]; n: Number; bits: uint64; f: FloatFormat): bool =
  ## Whether the number rounds to `bits + 1` rather than `bits`, the two
  ## floats around it. The text is 0.ddd * 10^point; `num / den` starts as
  ## midpoint / 10^point and loses the text's leading digits nine at a time.
  const Chunk = 1_000_000_000'u64
  var m = bits and ((1'u64 shl f.sigBits) - 1'u64)
  var p = int(bits shr f.sigBits)
  if p > 0: m = m or (1'u64 shl f.sigBits)
  else: p = 1
  m = 2'u64 * m + 1'u64
  let point = n.exponent + MaxMantissaDigits
  let twos = p + f.expMin - f.sigBits - 2 - point
  var num = default(Big)
  var den = default(Big)
  num[0] = uint32(m and 0xFFFFFFFF'u64)
  num[1] = uint32(m shr 32)
  den[0] = 1'u32
  scale(num, max(-point, 0), max(twos, 0))
  scale(den, max(point, 0), max(-twos, 0))
  var k = max(n.digitsStart, 0)
  let stop = min(n.digitsEnd, s.len)
  while k < stop and (s[k] == '0' or s[k] == '.' or s[k] == '_'): inc k
  while true:
    var digits = 0'u64
    for i in 0 ..< 9:
      while k < stop and not isDigit(s[k]): inc k     # `.` and `_`
      digits = digits * 10'u64
      if k < stop:
        digits = digits + uint64(ord(s[k]) - ord('0'))
        inc k
    # num = num * 10^9 - digits * den
    var a = 0'u64
    var b = 0'u64
    var borrow = 0'u64
    var rest = 0'u32
    for i in 0 ..< num.len:
      a = (a shr 32) + uint64(num[i]) * Chunk
      b = (b shr 32) + uint64(den[i]) * digits
      let d = (a and 0xFFFFFFFF'u64) - (b and 0xFFFFFFFF'u64) - borrow
      num[i] = uint32(d and 0xFFFFFFFF'u64)
      rest = rest or num[i]
      borrow = d shr 63
    if borrow != 0'u64: return true
    var below = true                  # num < den, from the low word up
    for i in 0 ..< num.len:
      if num[i] != den[i]: below = num[i] < den[i]
      elif i == 0: below = false
    if not below: return false
    if k >= stop:
      return rest == 0'u32 and (bits and 1'u64) != 0'u64    # tie to even

# ── putting it together ───────────────────────────────────────────────────

func decimalToBits(s: openArray[char]; n: Number; f: FloatFormat): uint64 =
  ## The bits of |value| when Clinger's fast path does not apply.
  let q = n.exponent
  if n.mantissa == 0'u64 or q < f.smallestPowerOfTen: return 0'u64
  if q > f.largestPowerOfTen: return uint64(f.infinitePower) shl f.sigBits
  # Both formats' decimal exponent ranges lie inside the table.
  {.assume: MinPow5 <= q and q <= MaxPow5.}
  var powHi = 0'u64
  var powLo = 0'u64
  pow5Start(q, powHi, powLo)
  if not n.manyDigits:
    # The first term alone usually decides. Its high word is at most 2 below
    # that of 5^q, so `hi` is at most 3 below that of the exact product. That
    # changes the rounding only if it carries out of the bits below the round
    # bit, or if those are all zero in the exact product: it may be a tie.
    var high = powHi
    var mid = powLo
    normalize(high, mid, 0'u64)
    let lz = leadingZeros(n.mantissa)
    var hi = 0'u64
    let lo = fullMul(n.mantissa shl lz, high, hi)
    let mask = 0xFFFFFFFFFFFFFFFF'u64 shr (f.sigBits + 3)
    if (0 <= q and q <= 27) or ((hi + 3'u64) and mask) > 3'u64:
      return roundProduct(hi, lo, lz, q, f)
  pow5Finish(q, powHi, powLo)
  if -27 <= q and q < 0: powLo = powLo + 1'u64    # rounded up, as in the proof
  result = scaleToBits(n.mantissa, q, powHi, powLo, f)
  # Dropped digits put the value in (mantissa, mantissa+1) * 10^exponent; if
  # both ends round alike, so does everything between.
  if n.manyDigits and
      scaleToBits(n.mantissa + 1'u64, q, powHi, powLo, f) != result and
      aboveMidpoint(s, n, result, f):
    inc result

# Clinger: a 24-bit integer and 10^10 are exact, so one IEEE operation rounds
# correctly. (i386 included: x87 registers have more than 2*24+2 significand
# bits, which makes rounding a second time harmless.)
const Pow10F32 = [1e0'f32, 1e1'f32, 1e2'f32, 1e3'f32, 1e4'f32, 1e5'f32,
  1e6'f32, 1e7'f32, 1e8'f32, 1e9'f32, 1e10'f32]

# The same with a 53-bit integer and 10^22, where there is a double FPU to do
# it. Not on other 32-bit targets: microcontrollers would call the soft-float
# library, which is no faster than Eisel–Lemire and has to be linked in, and
# the i386's x87 rounds a second time when it stores the double, which can be
# off by one ulp.
const HasFastFloat64 = sizeof(int) == 8 or defined(wasm32)
when HasFastFloat64:
  const Pow10F64 = [1e0, 1e1, 1e2, 1e3, 1e4, 1e5, 1e6, 1e7, 1e8, 1e9, 1e10,
    1e11, 1e12, 1e13, 1e14, 1e15, 1e16, 1e17, 1e18, 1e19, 1e20, 1e21, 1e22]

func parseFloat64*(s: openArray[char]; number: var float64): int =
  ## Reads a decimal float at the start of `s` into `number`, correctly
  ## rounded to nearest, ties to even. Returns the number of characters read,
  ## or 0 (leaving `number` alone) if `s` does not start with a float.
  var n = Number(mantissa: 0'u64, exponent: 0, negative: false,
                 manyDigits: false, digitsStart: 0, digitsEnd: 0, explicitExp: 0)
  result = scanNumber(s, n)
  if result > 0:
    when HasFastFloat64:
      if not n.manyDigits and n.mantissa <= (1'u64 shl 53) and
          -22 <= n.exponent and n.exponent <= 22:
        var value = float64(n.mantissa)
        if n.exponent < 0: value = value / Pow10F64[-n.exponent]
        else: value = value * Pow10F64[n.exponent]
        number = if n.negative: -value else: value
        return result
    number = cast[float64](decimalToBits(s, n, F64) or (uint64(n.negative) shl 63))
  else:
    # Only text without digits can be a special value.
    var isNan = false
    var negative = false
    result = scanSpecial(s, isNan, negative)
    if result > 0:
      if isNan: number = NaN
      elif negative: number = -Inf
      else: number = Inf

func parseFloat32*(s: openArray[char]; number: var float32): int =
  ## Like `parseFloat64`, rounding once, directly to binary32, never via a
  ## float64, which would round twice.
  var n = Number(mantissa: 0'u64, exponent: 0, negative: false,
                 manyDigits: false, digitsStart: 0, digitsEnd: 0, explicitExp: 0)
  result = scanNumber(s, n)
  if result > 0:
    if not n.manyDigits and n.mantissa <= (1'u64 shl 24) and
        -10 <= n.exponent and n.exponent <= 10:
      var value = float32(uint32(n.mantissa))
      if n.exponent < 0: value = value / Pow10F32[-n.exponent]
      else: value = value * Pow10F32[n.exponent]
      number = if n.negative: -value else: value
      return result
    number = cast[float32](uint32(decimalToBits(s, n, F32) or (uint64(n.negative) shl 31)))
  else:
    var isNan = false
    var negative = false
    result = scanSpecial(s, isNan, negative)
    if result > 0:
      if isNan: number = float32(NaN)
      elif negative: number = float32(-Inf)
      else: number = float32(Inf)
