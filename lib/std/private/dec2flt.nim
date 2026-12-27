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

include "../system/pow5"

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

func clz64(x: uint64): int32 {.intrinsic: "Clz".}

func leadingZeros(x: uint64): int =
  ## For x != 0 (the portable `Clz` intrinsic is undefined at 0).
  result = int(clz64(x))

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
    pow5Normalize(high, mid, 0'u64)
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
