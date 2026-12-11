#       Nimony
# (c) Copyright 2024 Andreas Rumpf
#
# See the file "license.txt", included in this
# distribution, for details about the copyright.

## Integer based arithmetic for compilers. Was `int128` in the old
## compiler but this one here is simpler and supports `NaN` for easy
## error handling.

type
  xint* = object
    nan: bool # overflow or invalid operation
    neg: bool # value is negative
    val: uint64

func zero*(): xint = xint(val: 0)

func createNaN*(): xint = xint(nan: true)

func isNaN*(x: xint): bool {.inline.} = x.nan
func isNegative*(x: xint): bool {.inline.} = x.neg

func asSigned*(x: xint; err: var bool): int64 =
  result = 0
  if x.nan:
    err = true
  else:
    if x.neg:
      if x.val > uint64(high(int64))+1:
        err = true
      else:
        # not `-int64(x.val)`: the magnitude of `low(int64)` is not an int64
        result = cast[int64](0'u64 - x.val)
    else:
      if x.val > uint64(high(int64)):
        err = true
      else:
        result = int64(x.val)

func asUnsigned*(x: xint; err: var bool): uint64 =
  result = 0'u64
  if x.nan:
    err = true
  else:
    if x.neg and x.val != 0'u64:
      err = true
    else:
      result = x.val

func `-`*(a: xint): xint =
  # Zero has no sign. This is sign-magnitude, so negating it would otherwise
  # mint a `-0` that `==` and `<` both read as *less* than `0` — and `-lo` with
  # `lo == 0` is exactly what `seedRangeFacts` builds for every `Natural`.
  if a.val == 0'u64: xint(nan: a.nan, neg: false, val: 0'u64)
  else: xint(nan: a.nan, neg: not a.neg, val: a.val)

func negate*(a: var xint) {.inline.} =
  if a.val != 0'u64: a.neg = not a.neg

func `+`*(a, b: xint): xint =
  if a.nan or b.nan:
    return xint(nan: true)

  # Both positive
  if not a.neg and not b.neg:
    result = xint(neg: false, val: a.val + b.val)
    if result.val < a.val:  # Overflow
      result.nan = true
    return result

  # Both negative
  if a.neg and b.neg:
    result = xint(neg: true, val: a.val + b.val)
    if result.val < a.val:  # Overflow
      result.nan = true
    return result

  # One negative, one positive - use subtraction
  if a.neg:
    # a is negative, b is positive
    if a.val > b.val:
      result = xint(neg: true, val: a.val - b.val)
    else:
      result = xint(neg: false, val: b.val - a.val)
  else:
    # a is positive, b is negative
    if b.val > a.val:
      result = xint(neg: true, val: b.val - a.val)
    else:
      result = xint(neg: false, val: a.val - b.val)

func `-`*(a, b: xint): xint =
  # Subtraction is addition of the negation
  result = a + (-b)

func `*`*(a, b: xint): xint =
  if a.nan or b.nan:
    return xint(nan: true)

  result = xint(
    nan: false,
    neg: a.neg != b.neg,  # XOR of signs
    val: a.val * b.val
  )

  # Check for overflow (requires casting to uint128 in Nim)
  if a.val != 0 and result.val div a.val != b.val:
    result.nan = true

func `div`*(a, b: xint): xint =
  if a.nan or b.nan or b.val == 0:
    return xint(nan: true)

  result = xint(
    nan: false,
    neg: a.neg != b.neg,  # XOR of signs
    val: a.val div b.val
  )

func `$`*(a: xint): string =
  if a.nan: "nan"
  elif a.neg: "-" & $a.val
  else: $a.val

func createXint*(x: int64): xint =
  if x == low(int64):
    xint(neg: true, val: uint64(high(int64)) + 1'u64)
  elif x < 0:
    xint(neg: true, val: uint64(-x))
  else:
    xint(neg: false, val: uint64(x))

template createXint*(x: uint64): xint =
  ## Template so that constant expressions like `createXint(1'u64 shl 8)`
  ## are folded by `expreval.eval` (OconstrX path) instead of shelling out
  ## a full sub-compile via `executeExpr`.
  xint(neg: false, val: uint64(x))

func `shl`*(a: xint, b: int): xint =
  if a.nan or b < 0:
    return xint(nan: true)

  result = xint(
    nan: false,
    neg: a.neg,
    val: a.val shl b
  )

  # Check for overflow
  if b >= 64 or (a.val shl b) shr b != a.val:
    result.nan = true

func `shr`*(a: xint, b: int): xint =
  ## Arithmetic shift: `a` divided by `2^b`, rounded toward negative infinity,
  ## as a signed `shr` computes at run time: `(-1) shr 1` is `-1`.
  if a.nan or b < 0:
    return xint(nan: true)

  if a.neg and a.val != 0'u64:
    # `-v shr b` is `-ceil(v / 2^b)`; shifting the magnitude alone would
    # round toward zero
    result = xint(nan: false, neg: true, val: ((a.val - 1'u64) shr b) + 1'u64)
  else:
    result = xint(nan: false, neg: false, val: a.val shr b)

func toTwos(a: xint): uint64 {.inline.} =
  ## 64 bit two's complement bit pattern of `a`.
  if a.neg: (not a.val) + 1'u64 else: a.val

func fromTwos(bits: uint64; signed: bool): xint {.inline.} =
  if signed and (bits shr 63) != 0'u64:
    xint(neg: true, val: (not bits) + 1'u64)
  else:
    xint(neg: false, val: bits)

func shlWrap*(a: xint, b: int): xint =
  ## `a shl b` on the 64 bit two's complement pattern: the bits shifted out
  ## are dropped, not an overflow. `mask` applies the type's width and sign.
  if a.nan or b < 0 or b >= 64: xint(nan: true)
  else: xint(nan: false, neg: false, val: toTwos(a) shl b)

# the bitwise ops work on the two's complement pattern, not on sign+magnitude
func `and`*(a, b: xint): xint =
  if a.nan or b.nan: xint(nan: true)
  else: fromTwos(toTwos(a) and toTwos(b), a.neg or b.neg)

func `or`*(a, b: xint): xint =
  if a.nan or b.nan: xint(nan: true)
  else: fromTwos(toTwos(a) or toTwos(b), a.neg or b.neg)

func `xor`*(a, b: xint): xint =
  if a.nan or b.nan: xint(nan: true)
  else: fromTwos(toTwos(a) xor toTwos(b), a.neg or b.neg)

func `not`*(a: xint): xint =
  # the result's signedness depends on the operand's type, which `xint` does
  # not track, so the raw pattern is returned; `mask` applies the sign.
  xint(
    nan: a.nan,
    neg: false,
    val: not toTwos(a)
  )

func `mod`*(a, b: xint): xint =
  # Modulo operation
  if a.nan or b.nan or b.val == 0:
    return xint(nan: true)

  result = xint(
    nan: false,
    # Modulo sign follows dividend's sign in most programming languages
    neg: a.neg,
    val: a.val mod b.val
  )

# Mask operations
func mask*(a: xint, bits: int, signed: bool = false): xint =
  # Create a mask with specified number of bits
  if a.nan or bits < 0 or bits > 64:
    return xint(nan: true)

  # the low `bits` bits of the two's complement pattern, not of the magnitude:
  # `-128` masked to a signed 8 bits stays `-128`
  let mask = if bits == 64: high(uint64) else: ((1'u64 shl bits) - 1)
  let v = toTwos(a) and mask
  if signed and bits > 0 and v shr (bits - 1) != 0:
    result = xint(nan: false, neg: true, val: (not v and mask) + 1)
  else:
    result = xint(nan: false, neg: false, val: v)

# Additional helper for bit manipulation
func getBit*(a: xint, pos: int): xint =
  # Get bit at specific position (0-indexed from least significant bit)
  if a.nan or pos < 0 or pos >= 64:
    return xint(nan: true)

  xint(
    nan: false,
    neg: false,
    val: uint64((a.val shr pos) and 1)
  )

func setBit*(a: xint, pos: int): xint =
  # Set bit at specific position
  if a.nan or pos < 0 or pos >= 64:
    return xint(nan: true)

  xint(
    nan: false,
    neg: a.neg,
    val: a.val or (1'u64 shl pos)
  )

func clearBit*(a: xint, pos: int): xint =
  # Clear bit at specific position
  if a.nan or pos < 0 or pos >= 64:
    return xint(nan: true)

  xint(
    nan: false,
    neg: a.neg,
    val: a.val and not(1'u64 shl pos)
  )


func `==`*(a, b: xint): bool =
  if a.nan:
    return b.nan
  elif b.nan:
    return false

  # Compare sign and value; zero is zero whichever sign it carries.
  if a.val == 0'u64 and b.val == 0'u64: return true
  a.neg == b.neg and a.val == b.val

func `<`*(a, b: xint): bool =
  if a.nan or b.nan:
    return false

  if a.val == 0'u64 and b.val == 0'u64: return false   # `-0 < 0` is false

  # Different signs
  if a.neg and not b.neg:
    return true
  if not a.neg and b.neg:
    return false

  # Same sign
  if a.neg:
    # For negative numbers, larger absolute value means smaller number
    a.val > b.val
  else:
    # For positive numbers, smaller absolute value means smaller number
    a.val < b.val

func `<=`*(a, b: xint): bool =
  a < b or a == b

func abs*(a: xint): xint =
  xint(
    nan: a.nan,
    neg: false,
    val: a.val
  )

func min*(a, b: xint): xint =
  if a.nan or b.nan:
    return xint(nan: true)

  if a < b: a else: b

func max*(a, b: xint): xint =
  if a.nan or b.nan:
    return xint(nan: true)

  if a > b: a else: b

func succ*(a: xint): xint = a + createXint 1'u64
func pred*(a: xint): xint = a - createXint 1'u64

func inc*(x: var xint) = x = x + createXint 1'u64

func toFloat64*(x: xint): float64 =
  if x.nan:
    NaN
  elif x.neg:
    -float64(x.val)
  else:
    float64(x.val)

when isMainModule and not defined(nimony):
  var a = createXint(10'i64)
  var b = createXint(-5'i64)
  echo a + b   # Outputs: "5"
  echo a - b   # Outputs: "15"
  echo a * b   # Outputs: "-50"
  echo a div b   # Outputs: "-2"
