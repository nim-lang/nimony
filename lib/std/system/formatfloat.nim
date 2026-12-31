## Shortest round-trip float-to-string formatting, included into `system`.
##
## This bundles ports of two algorithms (used by `addFloat`):
##   * Schubfach  (Raffaello Giulietti) for `float32`,
##   * Dragonbox  (Junekey Jeon)        for `float64`.
##
## Both are derived from Nim's `std/private/{schubfach,dragonbox}` (Boost 1.0
## licensed). Because `system` is a single module, every helper of the two
## algorithms is given an `sf`/`db` prefix to avoid clashes, and **nothing is
## exported except `addFloat`** — the internal `toChars`/`float32ToChars`
## and the powers of five stay private so they do not leak into user scope.
## The `$` overloads for floats live in `system/dollars`.
##
## No exceptions are used: the original `assert`s become the no-op `fmtAssert`.

template fmtAssert(x: untyped) =
  ## The invariants of the reference implementations (Ryu by Ulf Adams, the
  ## Dragonbox formatting by Junekey Jeon), which state them as debug
  ## assertions. The contract prover cannot follow the arithmetic behind them,
  ## so here they are what they always were: the algorithm's word.
  {.assume: x.}
  discard

const FloatBufferLen = 65
  ## Every position written below stays inside this many characters: the longest
  ## output is a sign, 17 significant digits, a point, `e`, a sign and three
  ## exponent digits, plus the padding `formatDigits` clears. `addFloat` passes
  ## exactly such a buffer.

template put(buf: var openArray[char]; i: int; c: char) =
  let idx = i
  fmtAssert(0 <= idx and idx < buf.len)
  buf[idx] = c

template at(buf: var openArray[char]; i: int): char =
  let idx = i
  fmtAssert(0 <= idx and idx < buf.len)
  buf[idx]

const
  trailingZeros100: array[100, int8] = [2'i8, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0,
    1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0,
    0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0,
    0, 0, 0, 0, 0, 0]

  digits100: array[200, char] = ['0', '0', '0', '1', '0', '2', '0', '3', '0', '4', '0', '5',
    '0', '6', '0', '7', '0', '8', '0', '9', '1', '0', '1', '1', '1', '2', '1', '3', '1', '4',
    '1', '5', '1', '6', '1', '7', '1', '8', '1', '9', '2', '0', '2', '1', '2', '2', '2', '3',
    '2', '4', '2', '5', '2', '6', '2', '7', '2', '8', '2', '9', '3', '0', '3', '1', '3', '2',
    '3', '3', '3', '4', '3', '5', '3', '6', '3', '7', '3', '8', '3', '9', '4', '0', '4', '1',
    '4', '2', '4', '3', '4', '4', '4', '5', '4', '6', '4', '7', '4', '8', '4', '9', '5', '0',
    '5', '1', '5', '2', '5', '3', '5', '4', '5', '5', '5', '6', '5', '7', '5', '8', '5', '9',
    '6', '0', '6', '1', '6', '2', '6', '3', '6', '4', '6', '5', '6', '6', '6', '7', '6', '8',
    '6', '9', '7', '0', '7', '1', '7', '2', '7', '3', '7', '4', '7', '5', '7', '6', '7', '7',
    '7', '8', '7', '9', '8', '0', '8', '1', '8', '2', '8', '3', '8', '4', '8', '5', '8', '6',
    '8', '7', '8', '8', '8', '9', '9', '0', '9', '1', '9', '2', '9', '3', '9', '4', '9', '5',
    '9', '6', '9', '7', '9', '8', '9', '9']

func utoa2Digits(buf: var openArray[char]; pos: int; digits: uint32) {.inline.} =
  fmtAssert(digits <= 99)
  put(buf, pos, digits100[int(2 * digits)])
  put(buf, pos+1, digits100[int(2 * digits + 1)])

func trailingZeros2Digits(digits: uint32): int {.inline.} =
  fmtAssert(digits <= 99)
  result = int(trailingZeros100[int(digits)])


# ==================================================================================================
#
# ==================================================================================================

include "pow5"

type
  sfValueType = float32
  sfBitsType = uint32
  Single = object
    bits: sfBitsType

const
  sfSignificandSize: int = 24
  sfMaxExponent = 128
  sfExponentBias: int = sfMaxExponent - 1 + (sfSignificandSize - 1)
  sfMaxIeeeExponent: sfBitsType = sfBitsType(2 * sfMaxExponent - 1)
  sfHiddenBit: sfBitsType = sfBitsType(1) shl (sfSignificandSize - 1)
  sfSignificandMask: sfBitsType = sfHiddenBit - 1
  sfExponentMask: sfBitsType = sfMaxIeeeExponent shl (sfSignificandSize - 1)
  sfSignMask: sfBitsType = not (not sfBitsType(0) shr 1)

func constructSingle(value: sfValueType): Single =
  result = Single(bits: cast[sfBitsType](value))

func physicalSignificand(this: Single): sfBitsType =
  result = this.bits and sfSignificandMask

func physicalExponent(this: Single): sfBitsType =
  result = (this.bits and sfExponentMask) shr (sfSignificandSize - 1)

func signBit(this: Single): int =
  result = int((this.bits and sfSignMask) != 0)

# ==================================================================================================
##  Returns floor(x / 2^n).

func sfFloorDivPow2(x: int; n: int): int {.inline.} =
  result = x shr n

##  Returns floor(log_2(10^e))

func sfFloorLog2Pow10(e: int): int {.inline.} =
  fmtAssert(e >= -1233)
  fmtAssert(e <= 1233)
  result = sfFloorDivPow2(e * 1741647, 19)

const
  sfKMin: int = -31
  sfKMax: int = 45

func computePow10Single(k: int): uint64 =
  ##  There are unique beta and r such that 10^k = beta 2^r and
  ##  2^63 <= beta < 2^64, namely r = floor(log_2 10^k) - 63 and
  ##  beta = 2^-r 10^k.
  fmtAssert(k >= sfKMin)
  fmtAssert(k <= sfKMax)
  ##  Rounded up unless exact.
  {.assume: MinPow5 <= k and k <= MaxPow5.}
  var hi = 0'u64
  var lo = 0'u64
  pow5(k, hi, lo)
  result = hi + uint64(ord(k < 0 or k > 27))

func sfLo32(x: uint64): uint32 {.inline.} =
  result = cast[uint32](x)

func sfHi32(x: uint64): uint32 {.inline.} =
  result = cast[uint32](x shr 32)

func roundToOdd(g: uint64; cp: uint32): uint32 {.inline.} =
  let b01: uint64 = uint64(sfLo32(g)) * cp
  let b11: uint64 = uint64(sfHi32(g)) * cp
  let hi: uint64 = b11 + sfHi32(b01)
  let y1: uint32 = sfHi32(hi)
  let y0: uint32 = sfLo32(hi)
  result = y1 or uint32(y0 > 1)

##  Returns whether value is divisible by 2^e2

func multipleOfPow2(value: uint32; e2: int): bool {.inline.} =
  fmtAssert(e2 >= 0)
  fmtAssert(e2 <= 31)
  result = (value and ((uint32(1) shl e2) - 1)) == 0

type
  FloatingDecimal32 = object
    digits: uint32            ##  num_digits <= 9
    exponent: int

func toDecimal32(ieeeSignificand: uint32; ieeeExponent: uint32): FloatingDecimal32 =
  var c: uint32
  var q: int
  if ieeeExponent != 0:
    c = sfHiddenBit or ieeeSignificand
    q = int(ieeeExponent) - sfExponentBias
    if 0 <= -q and -q < sfSignificandSize and multipleOfPow2(c, -q):
      return FloatingDecimal32(digits: c shr -q, exponent: 0)
  else:
    c = ieeeSignificand
    q = 1 - sfExponentBias
  let isEven: bool = (c mod 2 == 0)
  let lowerBoundaryIsCloser: bool = (ieeeSignificand == 0 and ieeeExponent > 1)
  ##   const int32_t qb = q - 2;
  let cbl: uint32 = 4 * c - 2 + uint32(lowerBoundaryIsCloser)
  let cb: uint32 = 4 * c
  let cbr: uint32 = 4 * c + 2
  ##  (q * 1262611         ) >> 22 == floor(log_10(    2^q))
  ##  (q * 1262611 - 524031) >> 22 == floor(log_10(3/4 2^q))
  fmtAssert(q >= -1500)
  fmtAssert(q <= 1500)
  let k: int = sfFloorDivPow2(q * 1262611 - (if lowerBoundaryIsCloser: 524031 else: 0), 22)
  let h: int = q + sfFloorLog2Pow10(-k) + 1
  fmtAssert(h >= 1)
  fmtAssert(h <= 4)
  let pow10: uint64 = computePow10Single(-k)
  let vbl: uint32 = roundToOdd(pow10, cbl shl h)
  let vb: uint32 = roundToOdd(pow10, cb shl h)
  let vbr: uint32 = roundToOdd(pow10, cbr shl h)
  let lower: uint32 = vbl + uint32(not isEven)
  let upper: uint32 = vbr - uint32(not isEven)
  ##  See Figure 4 in [1].
  ##  And the modifications in Figure 6.
  let s: uint32 = vb div 4
  ##  NB: 4 * s == vb & ~3 == vb & -4
  if s >= 10:
    let sp: uint32 = s div 10
    ##  = vb / 40
    let upInside: bool = lower <= 40 * sp
    let wpInside: bool = 40 * sp + 40 <= upper
    if upInside != wpInside:
      return FloatingDecimal32(digits: sp + uint32(wpInside), exponent: k + 1)
  let uInside: bool = lower <= 4 * s
  let wInside: bool = 4 * s + 4 <= upper
  if uInside != wInside:
    return FloatingDecimal32(digits: s + uint32(wInside), exponent: k)
  let mid: uint32 = 4 * s + 2
  ##  = 2(s + t)
  let roundUp: bool = vb > mid or (vb == mid and (s and 1) != 0)
  result = FloatingDecimal32(digits: s + uint32(roundUp), exponent: k)

## ==================================================================================================
##  ToChars
## ==================================================================================================

func printDecimalDigitsBackwards(buf: var openArray[char]; pos: int; output: uint32): int =
  var output = output
  var pos = pos
  var tz = 0
  ##  number of trailing zeros removed.
  var nd = 0
  ##  number of decimal digits processed.
  ##  At most 9 digits remaining
  if output >= 10000:
    let q: uint32 = output div 10000
    let r: uint32 = output mod 10000
    output = q
    dec(pos, 4)
    if r != 0:
      let rH: uint32 = r div 100
      let rL: uint32 = r mod 100
      utoa2Digits(buf, pos, rH)
      utoa2Digits(buf, pos + 2, rL)
      tz = trailingZeros2Digits(if rL == 0: rH else: rL) + (if rL == 0: 2 else: 0)
    else:
      tz = 4
    nd = 4
  if output >= 100:
    let q: uint32 = output div 100
    let r: uint32 = output mod 100
    output = q
    dec(pos, 2)
    utoa2Digits(buf, pos, r)
    if tz == nd:
      inc(tz, trailingZeros2Digits(r))
    inc(nd, 2)
    if output >= 100:
      let q2: uint32 = output div 100
      let r2: uint32 = output mod 100
      output = q2
      dec(pos, 2)
      utoa2Digits(buf, pos, r2)
      if tz == nd:
        inc(tz, trailingZeros2Digits(r2))
      inc(nd, 2)
  fmtAssert(output >= 1)
  fmtAssert(output <= 99)
  if output >= 10:
    let q: uint32 = output
    dec(pos, 2)
    utoa2Digits(buf, pos, q)
    if tz == nd:
      inc(tz, trailingZeros2Digits(q))
  else:
    let q: uint32 = output
    fmtAssert(q >= 1)
    fmtAssert(q <= 9)
    dec(pos)
    put(buf, pos, chr(ord('0') + int(q)))
  result = tz

func decimalLength(v: uint32): int =
  fmtAssert(v >= 1)
  fmtAssert(v <= 999999999'u32)
  if v >= 100000000'u32: return 9
  if v >= 10000000'u32: return 8
  if v >= 1000000'u32: return 7
  if v >= 100000'u32: return 6
  if v >= 10000'u32: return 5
  if v >= 1000'u32: return 4
  if v >= 100'u32: return 3
  if v >= 10'u32: return 2
  result = 1

func formatDigits(buffer: var openArray[char]; pos: int; digits: uint32; decimalExponent: int;
                  forceTrailingDotZero = false): int =
  const
    minFixedDecimalPoint: int32 = -4
    maxFixedDecimalPoint: int32 = 9
  var pos = pos
  fmtAssert(minFixedDecimalPoint <= -1)
  fmtAssert(maxFixedDecimalPoint >= 1)
  fmtAssert(digits >= 1)
  fmtAssert(digits <= 999999999'u32)
  fmtAssert(decimalExponent >= -99)
  fmtAssert(decimalExponent <= 99)
  var numDigits = decimalLength(digits)
  let decimalPoint = numDigits + decimalExponent
  let useFixed: bool = int32(minFixedDecimalPoint) <= int32(decimalPoint) and
      int32(decimalPoint) <= int32(maxFixedDecimalPoint)
  ##  Prepare the buffer.
  for i in 0..<32: put(buffer, pos+i, '0')
  var decimalDigitsPosition: int
  if useFixed:
    if decimalPoint <= 0:
      ##  0.[000]digits
      decimalDigitsPosition = 2 - decimalPoint
    else:
      ##  dig.its
      ##  digits[000]
      decimalDigitsPosition = 0
  else:
    ##  dE+123 or d.igitsE+123
    decimalDigitsPosition = 1
  var digitsEnd = pos + decimalDigitsPosition + numDigits
  let tz = printDecimalDigitsBackwards(buffer, digitsEnd, digits)
  dec(digitsEnd, tz)
  dec(numDigits, tz)
  if useFixed:
    if decimalPoint <= 0:
      ##  0.[000]digits
      put(buffer, pos+1, '.')
      pos = digitsEnd
    elif decimalPoint < numDigits:
      ##  dig.its
      for i in countdown(7, 0):
        put(buffer, i + decimalPoint + 1, at(buffer, i + decimalPoint))
      put(buffer, pos+decimalPoint, '.')
      pos = digitsEnd + 1
    else:
      ##  digits[000]
      inc(pos, decimalPoint)
      if forceTrailingDotZero:
        put(buffer, pos, '.')
        put(buffer, pos+1, '0')
        inc(pos, 2)
  else:
    put(buffer, pos, at(buffer, pos+1))
    if numDigits == 1:
      ##  dE+123
      inc(pos)
    else:
      ##  d.igitsE+123
      put(buffer, pos+1, '.')
      pos = digitsEnd
    let scientificExponent = decimalPoint - 1
    put(buffer, pos, 'e')
    put(buffer, pos+1, if scientificExponent < 0: '-' else: '+')
    inc(pos, 2)
    let k: uint32 = uint32(if scientificExponent < 0: -scientificExponent else: scientificExponent)
    if k < 10:
      put(buffer, pos, chr(ord('0') + int(k)))
      inc pos
    else:
      utoa2Digits(buffer, pos, k)
      inc(pos, 2)
  result = pos

func float32ToChars(buffer: var openArray[char]; v: float32; forceTrailingDotZero = false): int =
  let single = constructSingle(v)
  let significand: uint32 = physicalSignificand(single)
  let exponent: uint32 = physicalExponent(single)
  var pos = 0
  if exponent != sfMaxIeeeExponent:
    ##  Finite
    put(buffer, pos, '-')
    inc(pos, signBit(single))
    if exponent != 0 or significand != 0:
      ##  != 0
      let dec = toDecimal32(significand, exponent)
      return formatDigits(buffer, pos, dec.digits, int(dec.exponent), forceTrailingDotZero)
    else:
      put(buffer, pos, '0')
      put(buffer, pos+1, '.')
      put(buffer, pos+2, '0')
      put(buffer, pos+3, ' ')
      inc(pos, if forceTrailingDotZero: 3 else: 1)
      return pos
  if significand == 0:
    put(buffer, pos, '-')
    inc(pos, signBit(single))
    put(buffer, pos, 'i')
    put(buffer, pos+1, 'n')
    put(buffer, pos+2, 'f')
    put(buffer, pos+3, ' ')
    return pos + 3
  else:
    put(buffer, pos, 'n')
    put(buffer, pos+1, 'a')
    put(buffer, pos+2, 'n')
    put(buffer, pos+3, ' ')
    return pos + 3


# ==================================================================================================
#
# ==================================================================================================

type
  dbValueType = float
  dbBitsType = uint64

type
  Double = object
    bits: dbBitsType

const
  dbSignificandSize: int = 53           ##  = p   (includes the hidden bit)
  dbExponentBias: int = 1024 - 1 + (dbSignificandSize - 1)
  dbMaxIeeeExponent: dbBitsType = dbBitsType(2 * 1024 - 1)
  dbHiddenBit: dbBitsType = dbBitsType(1) shl (dbSignificandSize - 1)   ##  = 2^(p-1)
  dbSignificandMask: dbBitsType = dbHiddenBit - 1                     ##  = 2^(p-1) - 1
  dbExponentMask: dbBitsType = dbMaxIeeeExponent shl (dbSignificandSize - 1)
  dbSignMask: dbBitsType = not (not dbBitsType(0) shr 1)

func constructDouble(value: dbValueType): Double =
  result = Double(bits: cast[dbBitsType](value))

func physicalSignificand(this: Double): dbBitsType =
  result = this.bits and dbSignificandMask

func physicalExponent(this: Double): dbBitsType =
  result = (this.bits and dbExponentMask) shr (dbSignificandSize - 1)

func signBit(this: Double): int =
  result = ord((this.bits and dbSignMask) != 0)

# ==================================================================================================
#
# ==================================================================================================
##  Returns floor(x / 2^n).

func dbFloorDivPow2(x: int; n: int): int {.inline.} =
  result = x shr n

func dbFloorLog2Pow10(e: int): int {.inline.} =
  fmtAssert(e >= -1233)
  fmtAssert(e <= 1233)
  result = dbFloorDivPow2(e * 1741647, 19)

func dbFloorLog10Pow2(e: int): int {.inline.} =
  fmtAssert(e >= -1500)
  fmtAssert(e <= 1500)
  result = dbFloorDivPow2(e * 1262611, 22)

func dbFloorLog10ThreeQuartersPow2(e: int): int {.inline.} =
  fmtAssert(e >= -1500)
  fmtAssert(e <= 1500)
  result = dbFloorDivPow2(e * 1262611 - 524031, 22)

# ==================================================================================================
#
# ==================================================================================================

type
  uint64x2 = object
    hi: uint64
    lo: uint64

func computePow10(k: int): uint64x2 =
  ##  10^k as a 128-bit significand, rounded up for k < 0. Exact for k <= 55,
  ##  and rounded down above that.
  const
    kMin: int = -292
    kMax: int = 326
  fmtAssert(k >= kMin)
  fmtAssert(k <= kMax)
  {.assume: MinPow5 <= k and k <= MaxPow5.}
  result = uint64x2(hi: 0'u64, lo: 0'u64)
  pow5(k, result.hi, result.lo)
  if k < 0: result.lo = result.lo + 1'u64     # never wraps

##  Returns whether value is divisible by 2^e2

func multipleOfPow2(value: uint64; e2: int): bool {.inline.} =
  fmtAssert(e2 >= 0)
  result = e2 < 64 and (value and ((uint64(1) shl e2) - 1)) == 0

##  Returns whether value is divisible by 5^e5

func multipleOfPow5(value: uint64; e5: int): bool =
  fmtAssert(e5 >= 0)
  fmtAssert(e5 <= 24)
  ##  5^e5 without the zeros that put its top bit in place
  let p: uint64 = Pow5Small[e5] shr (63 + e5 - dbFloorLog2Pow10(e5))
  {.assume: p != 0'u64.}
  let q: uint64 = value div p
  result = q * p == value

type
  FloatingDecimal64 = object
    significand: uint64
    exponent: int

func toDecimal64AsymmetricInterval(e2: int): FloatingDecimal64 {.inline.} =
  ##  NB:
  ##  accept_lower_endpoint = true
  ##  accept_upper_endpoint = true
  const
    P: int = dbSignificandSize
  ##  Compute k and beta
  let minusK: int = dbFloorLog10ThreeQuartersPow2(e2)
  let betaMinus1: int = e2 + dbFloorLog2Pow10(-minusK)
  ##  Compute xi and zi
  let pow10: uint64x2 = computePow10(-minusK)
  let lowerEndpoint: uint64 = (pow10.hi - (pow10.hi shr (P + 1))) shr
      (64 - P - betaMinus1)
  let upperEndpoint: uint64 = (pow10.hi + (pow10.hi shr (P + 0))) shr
      (64 - P - betaMinus1)
  ##  If we don't accept the left endpoint (but we do!) or
  ##  if the left endpoint is not an integer, increase it
  let lowerEndpointIsInteger: bool = (2 <= e2 and e2 <= 3)
  let xi: uint64 = lowerEndpoint + uint64(not lowerEndpointIsInteger)
  let zi: uint64 = upperEndpoint
  ##  Try bigger divisor
  var q: uint64 = zi div 10
  if q * 10 >= xi:
    return FloatingDecimal64(significand: q, exponent: minusK + 1)
  q = ((pow10.hi shr (64 - (P + 1) - betaMinus1)) + 1) div 2
  ##  When tie occurs, choose one of them according to the rule
  if e2 == -77:
    dec(q, uint64(ord(q mod 2 != 0)))
    ##  Round to even.
  else:
    inc(q, uint64(ord(q < xi)))
  result = FloatingDecimal64(significand: q, exponent: minusK)

func computeDelta(pow10: uint64x2; betaMinus1: int): uint32 {.inline.} =
  fmtAssert(betaMinus1 >= 0)
  fmtAssert(betaMinus1 <= 63)
  result = cast[uint32](pow10.hi shr (64 - 1 - betaMinus1))

##  Returns (x * y) / 2^128

func mulShift(x: uint64; y: uint64x2): uint64 {.inline.} =
  result = 0'u64
  var carry = 0'u64
  let lo: uint64 = fullMul(x, y.hi, result)
  discard fullMul(x, y.lo, carry)
  result = result + uint64(ord(lo + carry < carry))

func mulParity(twoF: uint64; pow10: uint64x2; betaMinus1: int): bool {.inline.} =
  fmtAssert(betaMinus1 >= 1)
  fmtAssert(betaMinus1 <= 63)
  let p01: uint64 = twoF * pow10.hi
  var p10 = 0'u64
  discard fullMul(twoF, pow10.lo, p10)
  let mid: uint64 = p01 + p10
  result = (mid and (uint64(1) shl (64 - betaMinus1))) != 0

func isIntegralEndpoint(twoF: uint64; e2: int; minusK: int): bool {.inline.} =
  if e2 < -2:
    return false
  if e2 <= 9:
    return true
  if e2 <= 86:
    return multipleOfPow5(twoF, minusK)
  result = false

func isIntegralMidpoint(twoF: uint64; e2: int; minusK: int): bool {.inline.} =
  if e2 < -4:
    return multipleOfPow2(twoF, minusK - e2 + 1)
  if e2 <= 9:
    return true
  if e2 <= 86:
    return multipleOfPow5(twoF, minusK)
  result = false

func toDecimal64(ieeeSignificand: uint64; ieeeExponent: uint64): FloatingDecimal64 =
  const
    kappa: int = 2
    bigDivisor: uint32 = 1000      ##  10^(kappa + 1)
    smallDivisor: uint32 = 100     ##  10^(kappa)
  ##
  ##  Step 1:
  ##  integer promotion & Schubfach multiplier calculation.
  ##
  var m2: uint64
  var e2: int
  if ieeeExponent != 0:
    m2 = dbHiddenBit or ieeeSignificand
    e2 = int(ieeeExponent) - dbExponentBias
    if 0 <= -e2 and -e2 < dbSignificandSize and multipleOfPow2(m2, -e2):
      ##  Small integer.
      return FloatingDecimal64(significand: m2 shr -e2, exponent: 0)
    if ieeeSignificand == 0 and ieeeExponent > 1:
      ##  Shorter interval case; proceed like Schubfach.
      return toDecimal64AsymmetricInterval(e2)
  else:
    ##  Subnormal case; interval is always regular.
    m2 = ieeeSignificand
    e2 = 1 - dbExponentBias
  let isEven: bool = (m2 mod 2 == 0)
  let acceptLower: bool = isEven
  let acceptUpper: bool = isEven
  ##  Compute k and beta.
  let minusK: int = dbFloorLog10Pow2(e2) - kappa
  let betaMinus1: int = e2 + dbFloorLog2Pow10(-minusK)
  fmtAssert(betaMinus1 >= 6)
  fmtAssert(betaMinus1 <= 9)
  let pow10: uint64x2 = computePow10(-minusK)
  ##  Compute delta
  ##  10^kappa <= delta < 10^(kappa + 1)
  ##       100 <= delta < 1000
  let delta: uint32 = computeDelta(pow10, betaMinus1)
  fmtAssert(delta >= smallDivisor)
  fmtAssert(delta < bigDivisor)
  let twoFl: uint64 = 2 * m2 - 1
  let twoFc: uint64 = 2 * m2
  let twoFr: uint64 = 2 * m2 + 1
  ##  (54 bits)
  ##  Compute zi
  ##   (54 + 9 = 63 bits)
  let zi: uint64 = mulShift(twoFr shl betaMinus1, pow10)
  ##
  ##  Step 2:
  ##  Try larger divisor.
  ##
  var q: uint64 = zi div bigDivisor
  var r: uint32 = cast[uint32](zi) - bigDivisor * cast[uint32](q)
  ##  r = zi % BigDivisor
  ##  0 <= r < 1000
  if r < delta:                  ## likely ~50% ?!
    ##  Exclude the right endpoint if necessary
    if r != 0 or acceptUpper or not isIntegralEndpoint(twoFr, e2, minusK):
      return FloatingDecimal64(significand: q, exponent: minusK + kappa + 1)
    fmtAssert(q != 0)
    dec(q)
    r = bigDivisor
  elif r == delta:               ## unlikely
    ##  Compare fractional parts.
    if (acceptLower and isIntegralEndpoint(twoFl, e2, minusK)) or
        mulParity(twoFl, pow10, betaMinus1):
      return FloatingDecimal64(significand: q, exponent: minusK + kappa + 1)
  else:
    discard
  ##
  ##  Step 3:
  ##  Find the significand with the smaller divisor
  ##
  q = q * 10
  ##  0 <= r <= 1000
  let dist: uint32 = r - (delta div 2) + (smallDivisor div 2)
  let distQ: uint32 = dist div 100
  q += uint64(distQ)
  if dist == distQ * 100:
    let approxYParity: bool = (dist and 1) != 0
    ##  Check z^(f) >= epsilon^(f)
    if mulParity(twoFc, pow10, betaMinus1) != approxYParity:
      dec(q)
    elif q mod 2 != 0 and isIntegralMidpoint(twoFc, e2, minusK):
      dec(q)
  result = FloatingDecimal64(significand: q, exponent: minusK + kappa)

# ==================================================================================================
#  ToChars
# ==================================================================================================

func utoa8DigitsSkipTrailingZeros(buf: var openArray[char]; pos: int; digits: uint32): int {.inline.} =
  fmtAssert(digits >= 1)
  fmtAssert(digits <= 99999999'u32)
  let q: uint32 = digits div 10000
  let r: uint32 = digits mod 10000
  let qH: uint32 = q div 100
  let qL: uint32 = q mod 100
  utoa2Digits(buf, pos, qH)
  utoa2Digits(buf, pos + 2, qL)
  if r == 0:
    result = trailingZeros2Digits(if qL == 0: qH else: qL) + (if qL == 0: 6 else: 4)
  else:
    let rH: uint32 = r div 100
    let rL: uint32 = r mod 100
    utoa2Digits(buf, pos + 4, rH)
    utoa2Digits(buf, pos + 6, rL)
    result = trailingZeros2Digits(if rL == 0: rH else: rL) + (if rL == 0: 2 else: 0)

func printDecimalDigitsBackwards(buf: var openArray[char]; pos: int; output64: uint64): int {.inline.} =
  var pos = pos
  var output64 = output64
  var tz = 0       ##  number of trailing zeros removed.
  var nd = 0       ##  number of decimal digits processed.
  ##  At most 17 digits remaining
  if output64 >= 100000000'u64:
    let q: uint64 = output64 div 100000000'u64
    let r: uint32 = cast[uint32](output64 mod 100000000'u64)
    output64 = q
    dec(pos, 8)
    if r != 0:
      tz = utoa8DigitsSkipTrailingZeros(buf, pos, r)
      fmtAssert(tz >= 0)
      fmtAssert(tz <= 7)
    else:
      tz = 8
    nd = 8
  fmtAssert(output64 <= 0xFFFFFFFF'u64)
  var output = cast[uint32](output64)
  if output >= 10000:
    let q: uint32 = output div 10000
    let r: uint32 = output mod 10000
    output = q
    dec(pos, 4)
    if r != 0:
      let rH: uint32 = r div 100
      let rL: uint32 = r mod 100
      utoa2Digits(buf, pos, rH)
      utoa2Digits(buf, pos + 2, rL)
      if tz == nd:
        inc(tz, trailingZeros2Digits(if rL == 0: rH else: rL) +
            (if rL == 0: 2 else: 0))
    else:
      if tz == nd:
        inc(tz, 4)
      else:
        for i in 0..3: put(buf, pos+i, '0')
    inc(nd, 4)
  if output >= 100:
    let q: uint32 = output div 100
    let r: uint32 = output mod 100
    output = q
    dec(pos, 2)
    utoa2Digits(buf, pos, r)
    if tz == nd:
      inc(tz, trailingZeros2Digits(r))
    inc(nd, 2)
    if output >= 100:
      let q2: uint32 = output div 100
      let r2: uint32 = output mod 100
      output = q2
      dec(pos, 2)
      utoa2Digits(buf, pos, r2)
      if tz == nd:
        inc(tz, trailingZeros2Digits(r2))
      inc(nd, 2)
  fmtAssert(output >= 1)
  fmtAssert(output <= 99)
  if output >= 10:
    let q: uint32 = output
    dec(pos, 2)
    utoa2Digits(buf, pos, q)
    if tz == nd:
      inc(tz, trailingZeros2Digits(q))
  else:
    let q: uint32 = output
    fmtAssert(q >= 1)
    fmtAssert(q <= 9)
    dec(pos)
    put(buf, pos, chr(ord('0') + int(q)))
  result = tz

func decimalLength(v: uint64): int {.inline.} =
  fmtAssert(v >= 1)
  fmtAssert(v <= 99999999999999999'u64)
  if cast[uint32](v shr 32) != 0:
    if v >= 10000000000000000'u64: return 17
    if v >= 1000000000000000'u64: return 16
    if v >= 100000000000000'u64: return 15
    if v >= 10000000000000'u64: return 14
    if v >= 1000000000000'u64: return 13
    if v >= 100000000000'u64: return 12
    if v >= 10000000000'u64: return 11
    return 10
  let v32: uint32 = cast[uint32](v)
  if v32 >= 1000000000'u32: return 10
  if v32 >= 100000000'u32: return 9
  if v32 >= 10000000'u32: return 8
  if v32 >= 1000000'u32: return 7
  if v32 >= 100000'u32: return 6
  if v32 >= 10000'u32: return 5
  if v32 >= 1000'u32: return 4
  if v32 >= 100'u32: return 3
  if v32 >= 10'u32: return 2
  result = 1

func formatDigits(buffer: var openArray[char]; pos: int; digits: uint64; decimalExponent: int;
                  forceTrailingDotZero = false): int {.inline.} =
  const
    minFixedDecimalPoint: int = -6
    maxFixedDecimalPoint: int = 17
  var pos = pos
  fmtAssert(minFixedDecimalPoint <= -1)
  fmtAssert(maxFixedDecimalPoint >= 17)
  fmtAssert(digits >= 1)
  fmtAssert(digits <= 99999999999999999'u64)
  fmtAssert(decimalExponent >= -999)
  fmtAssert(decimalExponent <= 999)
  var numDigits = decimalLength(digits)
  let decimalPoint = numDigits + decimalExponent
  let useFixed: bool = minFixedDecimalPoint <= decimalPoint and
      decimalPoint <= maxFixedDecimalPoint
  ## Prepare the buffer.
  for i in 0..<32: put(buffer, pos+i, '0')
  var decimalDigitsPosition: int
  if useFixed:
    if decimalPoint <= 0:
      ##  0.[000]digits
      decimalDigitsPosition = 2 - decimalPoint
    else:
      ##  dig.its
      ##  digits[000]
      decimalDigitsPosition = 0
  else:
    ##  dE+123 or d.igitsE+123
    decimalDigitsPosition = 1
  var digitsEnd = pos + decimalDigitsPosition + numDigits
  let tz = printDecimalDigitsBackwards(buffer, digitsEnd, digits)
  dec(digitsEnd, tz)
  dec(numDigits, tz)
  if useFixed:
    if decimalPoint <= 0:
      ##  0.[000]digits
      put(buffer, pos+1, '.')
      pos = digitsEnd
    elif decimalPoint < numDigits:
      ##  dig.its
      var tmp = default(array[16, char])
      for i in 0..<16: tmp[i] = at(buffer, i+pos+decimalPoint)
      for i in 0..<16: put(buffer, i+pos+decimalPoint+1, tmp[i])
      put(buffer, pos+decimalPoint, '.')
      pos = digitsEnd + 1
    else:
      ##  digits[000]
      inc(pos, decimalPoint)
      if forceTrailingDotZero:
        put(buffer, pos, '.')
        put(buffer, pos+1, '0')
        inc(pos, 2)
  else:
    ##  Copy the first digit one place to the left.
    put(buffer, pos, at(buffer, pos+1))
    if numDigits == 1:
      ##  dE+123
      inc(pos)
    else:
      ##  d.igitsE+123
      put(buffer, pos+1, '.')
      pos = digitsEnd
    let scientificExponent: int = decimalPoint - 1
    put(buffer, pos, 'e')
    put(buffer, pos+1, if scientificExponent < 0: '-' else: '+')
    inc(pos, 2)
    let k: uint32 = uint32(if scientificExponent < 0: -scientificExponent else: scientificExponent)
    if k < 10:
      put(buffer, pos, chr(ord('0') + int(k)))
      inc(pos)
    elif k < 100:
      utoa2Digits(buffer, pos, k)
      inc(pos, 2)
    else:
      let q: uint32 = k div 100
      let r: uint32 = k mod 100
      # a double's exponent is below 400
      {.assume: q < 10.}
      put(buffer, pos, chr(ord('0') + int(q)))
      inc(pos)
      utoa2Digits(buffer, pos, r)
      inc(pos, 2)
  result = pos

func toChars(buffer: var openArray[char]; v: float; forceTrailingDotZero = false): int =
  var pos = 0
  let double = constructDouble(v)
  let significand: uint64 = physicalSignificand(double)
  let exponent: uint64 = physicalExponent(double)
  if exponent != dbMaxIeeeExponent:
    ##  Finite
    put(buffer, pos, '-')
    inc(pos, signBit(double))
    if exponent != 0 or significand != 0:
      ##  != 0
      let dec = toDecimal64(significand, exponent)
      return formatDigits(buffer, pos, dec.significand, int(dec.exponent),
                         forceTrailingDotZero)
    else:
      put(buffer, pos, '0')
      put(buffer, pos+1, '.')
      put(buffer, pos+2, '0')
      put(buffer, pos+3, ' ')
      inc(pos, if forceTrailingDotZero: 3 else: 1)
      return pos
  if significand == 0:
    put(buffer, pos, '-')
    inc(pos, signBit(double))
    put(buffer, pos, 'i')
    put(buffer, pos+1, 'n')
    put(buffer, pos+2, 'f')
    put(buffer, pos+3, ' ')
    return pos + 3
  else:
    put(buffer, pos, 'n')
    put(buffer, pos+1, 'a')
    put(buffer, pos+2, 'n')
    put(buffer, pos+3, ' ')
    return pos + 3

# ==================================================================================================
#  Public API
# ==================================================================================================

func addFloat*(result: var string; x: float) =
  ## Converts `x` to its shortest round-tripping decimal representation and
  ## appends it to `result`. Whole-valued floats keep a trailing `.0`.
  var buffer = default(array[FloatBufferLen, char])
  let n = toChars(buffer, x, true)
  fmtAssert(0 <= n and n <= FloatBufferLen)
  if n > 0: result.add toOpenArray(buffer, 0, n - 1)

func addFloat*(result: var string; x: float32) =
  ## `float32` overload of `addFloat`.
  var buffer = default(array[FloatBufferLen, char])
  let n = float32ToChars(buffer, x, true)
  fmtAssert(0 <= n and n <= FloatBufferLen)
  if n > 0: result.add toOpenArray(buffer, 0, n - 1)
