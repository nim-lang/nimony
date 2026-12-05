## These implementations are ported from the Rust compiler-builtins libm library.
## Original sources:
##   - sqrt: musl src/math/sqrt.c (direct port, correctly rounded)
##   - cbrt (f32): FreeBSD /usr/src/lib/msun/src/s_cbrtf.c
##   - cbrt (f64): core-math/src/binary64/cbrt/cbrt.c (Copyright (c) 2021-2022 Alexei Sibidanov)
##   - pow (f32): FreeBSD /usr/src/lib/msun/src/e_powf.c (Conversion to float by Ian Lance Taylor, Cygnus Support)
##   - pow (f64): musl src/math/pow.c, from Arm Optimized Routines (Copyright (c) 2018, Arm Limited; MIT)
##   - hypot (f32/f64): core-math (Copyright (c) 2022 Alexei Sibidanov)
##
import std/math/common
import std/math/frexp  # for isNaN, classify, signbit
import std/math/exponential  # for exp, ln

# ============================================================================
# SQRT Implementation — musl src/math/sqrt.c (Szabolcs Nagy, 2020)
# ============================================================================
# Correctly rounded, as IEEE 754 requires of sqrt: a 7-bit reciprocal square
# root estimate, two 32-bit and one 64-bit Goldschmidt iteration in fixed
# point, then an exact choice between the two nearest candidates. musl's
# FENV_SUPPORT block (rounding modes, inexact flag) is omitted: nimony has no
# floating-point environment, so the round-to-nearest result is returned.

func powerOfTwo64(exp: int): float64 {.inline.} =
  ## Exact power of two for the bounded exponent ranges used by the roots.
  cast[float64](uint64(exp + 1023) shl 52)

const RsqrtTab: array[128, uint16] = [
    0xb451'u16, 0xb2f0'u16, 0xb196'u16, 0xb044'u16, 0xaef9'u16, 0xadb6'u16, 0xac79'u16, 0xab43'u16,
    0xaa14'u16, 0xa8eb'u16, 0xa7c8'u16, 0xa6aa'u16, 0xa592'u16, 0xa480'u16, 0xa373'u16, 0xa26b'u16,
    0xa168'u16, 0xa06a'u16, 0x9f70'u16, 0x9e7b'u16, 0x9d8a'u16, 0x9c9d'u16, 0x9bb5'u16, 0x9ad1'u16,
    0x99f0'u16, 0x9913'u16, 0x983a'u16, 0x9765'u16, 0x9693'u16, 0x95c4'u16, 0x94f8'u16, 0x9430'u16,
    0x936b'u16, 0x92a9'u16, 0x91ea'u16, 0x912e'u16, 0x9075'u16, 0x8fbe'u16, 0x8f0a'u16, 0x8e59'u16,
    0x8daa'u16, 0x8cfe'u16, 0x8c54'u16, 0x8bac'u16, 0x8b07'u16, 0x8a64'u16, 0x89c4'u16, 0x8925'u16,
    0x8889'u16, 0x87ee'u16, 0x8756'u16, 0x86c0'u16, 0x862b'u16, 0x8599'u16, 0x8508'u16, 0x8479'u16,
    0x83ec'u16, 0x8361'u16, 0x82d8'u16, 0x8250'u16, 0x81c9'u16, 0x8145'u16, 0x80c2'u16, 0x8040'u16,
    0xff02'u16, 0xfd0e'u16, 0xfb25'u16, 0xf947'u16, 0xf773'u16, 0xf5aa'u16, 0xf3ea'u16, 0xf234'u16,
    0xf087'u16, 0xeee3'u16, 0xed47'u16, 0xebb3'u16, 0xea27'u16, 0xe8a3'u16, 0xe727'u16, 0xe5b2'u16,
    0xe443'u16, 0xe2dc'u16, 0xe17a'u16, 0xe020'u16, 0xdecb'u16, 0xdd7d'u16, 0xdc34'u16, 0xdaf1'u16,
    0xd9b3'u16, 0xd87b'u16, 0xd748'u16, 0xd61a'u16, 0xd4f1'u16, 0xd3cd'u16, 0xd2ad'u16, 0xd192'u16,
    0xd07b'u16, 0xcf69'u16, 0xce5b'u16, 0xcd51'u16, 0xcc4a'u16, 0xcb48'u16, 0xca4a'u16, 0xc94f'u16,
    0xc858'u16, 0xc764'u16, 0xc674'u16, 0xc587'u16, 0xc49d'u16, 0xc3b7'u16, 0xc2d4'u16, 0xc1f4'u16,
    0xc116'u16, 0xc03c'u16, 0xbf65'u16, 0xbe90'u16, 0xbdbe'u16, 0xbcef'u16, 0xbc23'u16, 0xbb59'u16,
    0xba91'u16, 0xb9cc'u16, 0xb90a'u16, 0xb84a'u16, 0xb78c'u16, 0xb6d0'u16, 0xb617'u16, 0xb560'u16]

func mul32(a, b: uint64): uint64 {.inline.} =
  ## a*b*2^-32 - e, 0 <= e < 1 (a, b < 2^32)
  (a * b) shr 32

func mul64(a, b: uint64): uint64 {.inline.} =
  ## a*b*2^-64 - e, 0 <= e < 3
  let ahi = a shr 32
  let alo = a and 0xffffffff'u64
  let bhi = b shr 32
  let blo = b and 0xffffffff'u64
  ahi * bhi + ((ahi * blo) shr 32) + ((alo * bhi) shr 32)

func sqrtBits64(x: float64): float64 =
  var ix = cast[uint64](x)
  var top = ix shr 52
  if top - 0x001'u64 >= 0x7ff'u64 - 0x001'u64:
    # x < 0x1p-1022 or inf or nan
    if ix * 2'u64 == 0'u64: return x                 # +-0
    if ix == 0x7ff0000000000000'u64: return x       # +inf
    if ix > 0x7ff0000000000000'u64: return (x - x) / (x - x)   # nan, x < 0
    # subnormal: normalize (unsigned wraparound is intended, as in musl)
    ix = cast[uint64](x * 4503599627370496.0)       # 0x1p52
    top = (ix shr 52) - 52'u64
  # x = 4^e m, m in [1, 4) as fixed point 2.62; 2^e is the result's exponent
  let even = (top and 1'u64) != 0'u64
  var m = (ix shl 11) or 0x8000000000000000'u64
  if even: m = m shr 1
  top = (top + 0x3ff'u64) shr 1
  const three = 0xc0000000'u64
  let i = (ix shr 46) mod 128'u64
  var r = uint64(RsqrtTab[int(i)]) shl 16
  var s = mul32(m shr 32, r)
  var d = mul32(s, r)
  var u = three - d
  r = (mul32(r, u) shl 1) and 0xffffffff'u64
  s = (mul32(s, u) shl 1) and 0xffffffff'u64
  d = mul32(s, r)
  u = three - d
  r = (mul32(r, u) shl 1) and 0xffffffff'u64
  r = r shl 32
  s = mul64(m, r)
  d = mul64(s, r)
  u = (three shl 32) - d
  s = mul64(s, u)                                   # repr 3.61
  s = (s - 2'u64) shr 9                             # repr 12.52
  # s < sqrt(m) < s + 0x1.09p-52: the nearest result is s or s + 2^-52
  let d0 = (m shl 42) - s * s
  let d1 = s - d0
  s += d1 shr 63
  s = s and 0x000fffffffffffff'u64
  s = s or (top shl 52)
  cast[float64](s)

const HardwareSqrt = defined(amd64) or defined(arm64) or
                     not (defined(nimNativeBackend) or defined(wasm32))
  ## Where the `Sqrt` intrinsic has a lowering: every C-backend target (a GCC
  ## builtin) and the native targets whose row lists them. IEEE 754 requires
  ## the same correctly rounded result from both arms.

when HardwareSqrt:
  func sqrt*(x: float32): float32 {.intrinsic: "Sqrt".}
    ## Square root for f32, correctly rounded (`sqrtss` / `fsqrt`).
  func sqrt*(x: float64): float64 {.intrinsic: "Sqrt".}
    ## Square root for f64, correctly rounded (`sqrtsd` / `fsqrt`).
else:
  func sqrt*(x: float32): float32 =
    ## Square root for f32: the correctly rounded f64 root rounds correctly to
    ## f32 (binary64 carries more than 2*24 + 2 bits).
    float32(sqrtBits64(float64(x)))

  func sqrt*(x: float64): float64 =
    ## Square root for f64, correctly rounded (musl sqrt.c).
    sqrtBits64(x)

# ============================================================================
# CBRT Implementation
# ============================================================================
# origin: FreeBSD /usr/src/lib/msun/src/s_cbrtf.c
# Conversion to float by Ian Lance Taylor, Cygnus Support, ian@cygnus.com.
# Debugged and optimized by Bruce D. Evans.
#
# cbrtf(x) - Return cube root of x

func cbrt*(x: float32): float32 =
  ## Cube root for f32
  ## origin: FreeBSD /usr/src/lib/msun/src/s_cbrtf.c
  const B1: uint32 = 709958130  # B1 = (127-127.0/3-0.03306235651)*2**23
  const B2: uint32 = 642849266  # B2 = (127-127.0/3-24/3-0.03306235651)*2**23
  const X1P24 = 16777216.0'f32  # 0x1p24f === 2 ^ 24

  let x1p24 = X1P24
  var r: float64
  var t: float64
  var ui: uint32 = cast[uint32](x)
  var hx: uint32 = ui and 0x7fffffff'u32

  if hx >= 0x7f800000'u32:
    # cbrt(NaN,INF) is itself
    return x + x

  # rough cbrt to 5 bits
  if hx < 0x00800000'u32:
    # zero or subnormal?
    if hx == 0'u32:
      return x  # cbrt(+-0) is itself
    ui = cast[uint32](x * x1p24)
    hx = ui and 0x7fffffff'u32
    hx = hx div 3 + B2
  else:
    hx = hx div 3 + B1

  ui = ui and 0x80000000'u32
  ui = ui or hx

  # First step Newton iteration (solving t*t-x/t == 0) to 16 bits.
  # In double precision so that its terms can be arranged for efficiency
  # without causing overflow or underflow.
  t = float64(cast[float32](ui))
  r = t * t * t
  t = t * (float64(x) + float64(x) + r) / (float64(x) + r + r)

  # Second step Newton iteration to 47 bits.  In double precision for
  # efficiency and accuracy.
  r = t * t * t
  t = t * (float64(x) + float64(x) + r) / (float64(x) + r + r)

  # rounding to 24 bits is perfect in round-to-nearest mode
  return float32(t)

func cbrt*(x: float64): float64 =
  ## Cube root for f64, using exponent-scaled Newton iteration.
  if x == 0'f64 or classify(x) in {fcInf, fcNegInf, fcNan}:
    return x

  # Keep the Newton iteration in a compact range. Starting at abs(x) makes
  # convergence take hundreds of steps for large inputs and loses accuracy
  # even for small integers such as 8.
  var part = frexp(x.abs)
  var rem = part.exp mod 3
  if rem < 0:
    rem += 3
  part.frac *= powerOfTwo64(rem)
  let scaleExp = part.exp - rem

  var guess = 1.0
  for _ in 0..6:
    let guess2 = guess * guess
    guess = (2.0 * guess + part.frac / guess2) / 3.0
  guess += (part.frac - guess * guess * guess) / (3.0 * guess * guess)

  result = guess * powerOfTwo64(scaleExp div 3)
  if signbit(x):
    result = -result

# ============================================================================
# POW (f32) Implementation
# ============================================================================
# origin: FreeBSD /usr/src/lib/msun/src/e_powf.c
# (the f64 pow further down is a different algorithm with its own header)
#
# Conversion to float by Ian Lance Taylor, Cygnus Support, ian@cygnus.com.
#
# ====================================================
# Copyright (C) 2004 by Sun Microsystems, Inc. All rights reserved.
# ====================================================
#
# pow(x,y) return x**y
#
#                    n
# Method:  Let x =  2   * (1+f)
#      1. Compute and return log2(x) in two pieces:
#              log2(x) = w1 + w2,
#         where w1 has 53-24 = 29 bit trailing zeros.
#      2. Perform y*log2(x) = n+y' by simulating multi-precision
#         arithmetic, where |y'|<=0.5.
#      3. Return x**y = 2**n*exp(y'*log2)
#
# Special cases:
#      1.  (anything) ** 0  is 1
#      2.  1 ** (anything)  is 1
#      3.  (anything except 1) ** NAN is NAN
#      4.  NAN ** (anything except 0) is NAN
#      5.  +-(|x| > 1) **  +INF is +INF
#      6.  +-(|x| > 1) **  -INF is +0
#      7.  +-(|x| < 1) **  +INF is +0
#      8.  +-(|x| < 1) **  -INF is +INF
#      9.  -1          ** +-INF is 1
#      10. +0 ** (+anything except 0, NAN)               is +0
#      11. -0 ** (+anything except 0, NAN, odd integer)  is +0
#      12. +0 ** (-anything except 0, NAN)               is +INF, raise divbyzero
#      13. -0 ** (-anything except 0, NAN, odd integer)  is +INF, raise divbyzero
#      14. -0 ** (+odd integer) is -0
#      15. -0 ** (-odd integer) is -INF, raise divbyzero
#      16. +INF ** (+anything except 0,NAN) is +INF
#      17. +INF ** (-anything except 0,NAN) is +0
#      18. -INF ** (+odd integer) is -INF
#      19. -INF ** (anything) = -0 ** (-anything), (anything except odd integer)
#      20. (anything) ** 1 is (anything)
#      21. (anything) ** -1 is 1/(anything)
#      22. (-anything) ** (integer) is (-1)**(integer)*(+anything**integer)
#      23. (-anything except 0 and inf) ** (non-integer) is NAN

const BP_F32: array[2, float32] = [1.0'f32, 1.5'f32]
const DP_H_F32: array[2, float32] = [0.0'f32, 5.84960938e-01'f32]
const DP_L_F32: array[2, float32] = [0.0'f32, 1.56322085e-06'f32]
const TWO24_F32 = 16777216.0'f32
const HUGE_F32 = 1.0e30'f32
const TINY_F32 = 1.0e-30'f32
const L1_F32 = 6.0000002384e-01'f32
const L2_F32 = 4.2857143283e-01'f32
const L3_F32 = 3.3333334327e-01'f32
const L4_F32 = 2.7272811532e-01'f32
const L5_F32 = 2.3066075146e-01'f32
const L6_F32 = 2.0697501302e-01'f32
const P1_F32 = 1.6666667163e-01'f32
const P2_F32 = -2.7777778450e-03'f32
const P3_F32 = 6.6137559770e-05'f32
const P4_F32 = -1.6533901999e-06'f32
const P5_F32 = 4.1381369442e-08'f32
const LG2_F32 = 6.9314718246e-01'f32
const LG2_H_F32 = 6.93145752e-01'f32
const LG2_L_F32 = 1.42860654e-06'f32
const OVT_F32 = 4.2995665694e-08'f32
const CP_F32 = 9.6179670095e-01'f32
const CP_H_F32 = 9.6191406250e-01'f32
const CP_L_F32 = -1.1736857402e-04'f32
const IVLN2_F32 = 1.4426950216e+00'f32
const IVLN2_H_F32 = 1.4426879883e+00'f32
const IVLN2_L_F32 = 7.0526075433e-06'f32


func powScale32(x: float32, n: int32): float32 {.inline.} =
  ## Scale by 2^n, including subnormal results, as fdlibm's scalbnf does.
  if n < -126:
    let scale = cast[float32]((n + 25 + 127).uint32 shl 23)
    return (x * scale) * cast[float32](0x33000000'u32) # 2^-25
  if n > 127:
    return (x * 2'f32) * cast[float32](0x7f000000'u32) # 2^127
  x * cast[float32]((n + 127).uint32 shl 23)

func pow*(x, y: float32): float32 =
  ## Port of FreeBSD msun e_powf.c (fdlibm), converted by Ian Lance Taylor.
  var hx = cast[int32](cast[uint32](x))
  let hy = cast[int32](cast[uint32](y))
  var ix = hx and 0x7fffffff'i32
  let iy = hy and 0x7fffffff'i32
  var ax, z, zH, zL, pH, pL, y1, t1, t2, r, sn, t, u, v, w: float32
  var i, j, k, n, yisint, isBits: int32

  if iy == 0: return 1'f32
  if hx == 0x3f800000'i32: return 1'f32
  if ix > 0x7f800000'i32 or iy > 0x7f800000'i32: return x + y

  yisint = 0
  if hx < 0:
    if iy >= 0x4b800000'i32:
      yisint = 2
    elif iy >= 0x3f800000'i32:
      k = (iy shr 23) - 0x7f
      j = iy shr (23 - k)
      if (j shl (23 - k)) == iy:
        yisint = 2 - (j and 1)

  if ix == 0 and hx < 0:
    if hy < 0:
      return if yisint == 1: -Inf.float32 else: Inf.float32
    return if yisint == 1: cast[float32](0x80000000'u32) else: 0'f32

  if iy == 0x7f800000'i32:
    if ix == 0x3f800000'i32: return 1'f32
    if ix > 0x3f800000'i32:
      return if hy >= 0: y else: 0'f32
    return if hy >= 0: 0'f32 else: -y
  if iy == 0x3f800000'i32: return if hy >= 0: x else: 1'f32 / x
  if hy == 0x40000000'i32: return x * x
  if hy == 0x3f000000'i32 and hx >= 0: return sqrt(x)

  ax = x.abs
  if ix == 0x7f800000'i32 or ix == 0 or ix == 0x3f800000'i32:
    z = ax
    if hy < 0: z = 1'f32 / z
    if hx < 0:
      if ((ix - 0x3f800000'i32) or yisint) == 0:
        z = (z - z) / (z - z)
      elif yisint == 1:
        z = cast[float32](cast[uint32](z) xor 0x80000000'u32)
    return z

  sn = 1'f32
  if hx < 0:
    if yisint == 0: return (x - x) / (x - x)
    if yisint == 1: sn = -1'f32

  if iy > 0x4d000000'i32:
    if ix < 0x3f7ffff8'i32: return if hy < 0: sn * HUGE_F32 * HUGE_F32 else: sn * TINY_F32 * TINY_F32
    if ix > 0x3f800007'i32: return if hy > 0: sn * HUGE_F32 * HUGE_F32 else: sn * TINY_F32 * TINY_F32
    t = ax - 1'f32
    w = (t * t) * (0.5'f32 - t * (0.333333333333'f32 - t * 0.25'f32))
    u = IVLN2_H_F32 * t
    v = t * IVLN2_L_F32 - w * IVLN2_F32
    t1 = u + v
    isBits = cast[int32](cast[uint32](t1) and 0xfffff000'u32)
    t1 = cast[float32](cast[uint32](isBits))
    t2 = v - (t1 - u)
  else:
    var s2, sH, sL, tH, tL: float32
    n = 0
    if ix < 0x00800000'i32:
      ax *= TWO24_F32
      n -= 24
      ix = cast[int32](cast[uint32](ax))
    n += (ix shr 23) - 0x7f
    j = ix and 0x007fffff'i32
    ix = j or 0x3f800000'i32
    if j <= 0x1cc471'i32:
      k = 0
    elif j < 0x5db3d7'i32:
      k = 1
    else:
      k = 0
      n += 1
      ix -= 0x00800000'i32
    ax = cast[float32](cast[uint32](ix))

    u = ax - BP_F32[k]
    v = 1'f32 / (ax + BP_F32[k])
    let s = u * v
    sH = s
    isBits = cast[int32](cast[uint32](sH) and 0xfffff000'u32)
    sH = cast[float32](cast[uint32](isBits))
    isBits = cast[int32]((((cast[uint32](ix) shr 1) and 0xfffff000'u32) or 0x20000000'u32))
    tH = cast[float32](cast[uint32](isBits) + 0x00400000'u32 + (cast[uint32](k) shl 21))
    tL = ax - (tH - BP_F32[k])
    sL = v * ((u - sH * tH) - sH * tL)
    s2 = s * s
    r = s2 * s2 * (L1_F32 + s2 * (L2_F32 + s2 * (L3_F32 + s2 * (L4_F32 + s2 * (L5_F32 + s2 * L6_F32)))))
    r += sL * (sH + s)
    s2 = sH * sH
    tH = 3'f32 + s2 + r
    isBits = cast[int32](cast[uint32](tH) and 0xfffff000'u32)
    tH = cast[float32](cast[uint32](isBits))
    tL = r - ((tH - 3'f32) - s2)
    u = sH * tH
    v = sL * tH + tL * s
    pH = u + v
    isBits = cast[int32](cast[uint32](pH) and 0xfffff000'u32)
    pH = cast[float32](cast[uint32](isBits))
    pL = v - (pH - u)
    zH = CP_H_F32 * pH
    zL = CP_L_F32 * pH + pL * CP_F32 + DP_L_F32[k]
    t = float32(n)
    t1 = ((zH + zL) + DP_H_F32[k]) + t
    isBits = cast[int32](cast[uint32](t1) and 0xfffff000'u32)
    t1 = cast[float32](cast[uint32](isBits))
    t2 = zL - (((t1 - t) - DP_H_F32[k]) - zH)

  isBits = cast[int32](cast[uint32](y) and 0xfffff000'u32)
  y1 = cast[float32](cast[uint32](isBits))
  pL = (y - y1) * t1 + y * t2
  pH = y1 * t1
  z = pL + pH
  j = cast[int32](cast[uint32](z))
  if j > 0x43000000'i32: return sn * HUGE_F32 * HUGE_F32
  if j == 0x43000000'i32 and pL + OVT_F32 > z - pH: return sn * HUGE_F32 * HUGE_F32
  if (j and 0x7fffffff'i32) > 0x43160000'i32: return sn * TINY_F32 * TINY_F32
  if j == cast[int32](0xc3160000'u32) and pL <= z - pH: return sn * TINY_F32 * TINY_F32

  i = j and 0x7fffffff'i32
  k = (i shr 23) - 0x7f
  n = 0
  if i > 0x3f000000'i32:
    n = j + (0x00800000'i32 shr (k + 1))
    k = ((n and 0x7fffffff'i32) shr 23) - 0x7f
    t = cast[float32](cast[uint32](n) and not (0x007fffff'u32 shr k))
    n = ((n and 0x007fffff'i32) or 0x00800000'i32) shr (23 - k)
    if j < 0: n = -n
    pH -= t
  t = pL + pH
  isBits = cast[int32](cast[uint32](t) and 0xffff8000'u32)
  t = cast[float32](cast[uint32](isBits))
  u = t * LG2_H_F32
  v = (pL - (t - pH)) * LG2_F32 + t * LG2_L_F32
  z = u + v
  w = v - (z - u)
  t = z * z
  t1 = z - t * (P1_F32 + t * (P2_F32 + t * (P3_F32 + t * (P4_F32 + t * P5_F32))))
  r = (z * t1) / (t1 - 2'f32) - (w + z * w)
  z = 1'f32 - (r - z)
  j = cast[int32](cast[uint32](z))
  j += n shl 23
  if (j shr 23) <= 0:
    z = powScale32(z, n)
  else:
    z = cast[float32](cast[uint32](j))
  sn * z

# ============================================================================
# POW (f64) — Arm Optimized Routines `math/pow.c`, as carried by musl
# ============================================================================
# origin: musl src/math/pow.c, pow_data.c, exp_data.c
# Copyright (c) 2018, Arm Limited. SPDX-License-Identifier: MIT
# (algorithm and tables by Szabolcs Nagy)
#
# Method: x = 2^k z with z in [0x1.69555p-1, 0x1.69555p0), split into 128
# subintervals; log(x) = k ln2 + log(c) + log1p(z/c - 1) with c near the centre
# of the subinterval, 1/c and log(c) from a table, the rest a degree-7
# polynomial. log(x) is returned as a rounded value plus a tail of about 15
# extra bits. y*log(x) is formed as a high and a low part, and exp of it is
# 2^(k/128) from a second table times a degree-5 polynomial. No division.
# Worst-case error 0.54 ulp (the paths without fma: 0.511 ulp from exp plus
# the relative error 1.5 * 2^-68 of the logarithm).
#
# This is the non-fma variant of the C source at musl commit e4dd6530, without
# its errno handling. The results are musl's in all four rounding modes
# (round-to-nearest is the one the error bound is for). Like musl as it is
# built (WANT_SNAN 0), a signaling NaN is treated as a quiet one. One
# addition: y = 1, -1, 2 and (for x with a clear sign bit) 0.5 return x, 1/x,
# x*x and sqrt(x) directly, as the fdlibm port did.

const
  PowLn2Hi = 0x3FE62E42FEFA3800'u64   # 0x1.62e42fefa3800p-1
  PowLn2Lo = 0x3D2EF35793C76730'u64   # 0x1.ef35793c76730p-45
  PowLogPoly: array[7, uint64] = [  # log1p polynomial, scaled; the leading coefficient 1 is implied
    0xBFE0000000000000'u64, 0xBFE5555555555560'u64, 0x3FE0000000000006'u64, 0x3FE999999959554E'u64,
    0xBFE555555529A47A'u64, 0xBFF2495B9B4845E9'u64, 0x3FF0002B8B263FC3'u64]
  PowLogTab: array[384, uint64] = [  # 128 x (1/c, log(c) rounded, its tail)
    0x3FF6A00000000000'u64, 0xBFD62C82F2B9C800'u64, 0x3CFAB42428375680'u64,
    0x3FF6800000000000'u64, 0xBFD5D1BDBF580800'u64, 0xBD1CA508D8E0F720'u64,
    0x3FF6600000000000'u64, 0xBFD5767717455800'u64, 0xBD2362A4D5B6506D'u64,
    0x3FF6400000000000'u64, 0xBFD51AAD872DF800'u64, 0xBCE684E49EB067D5'u64,
    0x3FF6200000000000'u64, 0xBFD4BE5F95777800'u64, 0xBD041B6993293EE0'u64,
    0x3FF6000000000000'u64, 0xBFD4618BC21C6000'u64, 0x3D13D82F484C84CC'u64,
    0x3FF5E00000000000'u64, 0xBFD404308686A800'u64, 0x3CDC42F3ED820B3A'u64,
    0x3FF5C00000000000'u64, 0xBFD3A64C55694800'u64, 0x3D20B1C686519460'u64,
    0x3FF5A00000000000'u64, 0xBFD347DD9A988000'u64, 0x3D25594DD4C58092'u64,
    0x3FF5800000000000'u64, 0xBFD2E8E2BAE12000'u64, 0x3D267B1E99B72BD8'u64,
    0x3FF5600000000000'u64, 0xBFD2895A13DE8800'u64, 0x3D15CA14B6CFB03F'u64,
    0x3FF5600000000000'u64, 0xBFD2895A13DE8800'u64, 0x3D15CA14B6CFB03F'u64,
    0x3FF5400000000000'u64, 0xBFD22941FBCF7800'u64, 0xBD165A242853DA76'u64,
    0x3FF5200000000000'u64, 0xBFD1C898C1699800'u64, 0xBD1FAFBC68E75404'u64,
    0x3FF5000000000000'u64, 0xBFD1675CABABA800'u64, 0x3D1F1FC63382A8F0'u64,
    0x3FF4E00000000000'u64, 0xBFD1058BF9AE4800'u64, 0xBD26A8C4FD055A66'u64,
    0x3FF4C00000000000'u64, 0xBFD0A324E2739000'u64, 0xBD0C6BEE7EF4030E'u64,
    0x3FF4A00000000000'u64, 0xBFD0402594B4D000'u64, 0xBCF036B89EF42D7F'u64,
    0x3FF4A00000000000'u64, 0xBFD0402594B4D000'u64, 0xBCF036B89EF42D7F'u64,
    0x3FF4800000000000'u64, 0xBFCFB9186D5E4000'u64, 0x3D0D572AAB993C87'u64,
    0x3FF4600000000000'u64, 0xBFCEF0ADCBDC6000'u64, 0x3D2B26B79C86AF24'u64,
    0x3FF4400000000000'u64, 0xBFCE27076E2AF000'u64, 0xBD172F4F543FFF10'u64,
    0x3FF4200000000000'u64, 0xBFCD5C216B4FC000'u64, 0x3D21BA91BBCA681B'u64,
    0x3FF4000000000000'u64, 0xBFCC8FF7C79AA000'u64, 0x3D27794F689F8434'u64,
    0x3FF4000000000000'u64, 0xBFCC8FF7C79AA000'u64, 0x3D27794F689F8434'u64,
    0x3FF3E00000000000'u64, 0xBFCBC286742D9000'u64, 0x3D194EB0318BB78F'u64,
    0x3FF3C00000000000'u64, 0xBFCAF3C94E80C000'u64, 0x3CBA4E633FCD9066'u64,
    0x3FF3A00000000000'u64, 0xBFCA23BC1FE2B000'u64, 0xBD258C64DC46C1EA'u64,
    0x3FF3A00000000000'u64, 0xBFCA23BC1FE2B000'u64, 0xBD258C64DC46C1EA'u64,
    0x3FF3800000000000'u64, 0xBFC9525A9CF45000'u64, 0xBD2AD1D904C1D4E3'u64,
    0x3FF3600000000000'u64, 0xBFC87FA06520D000'u64, 0x3D2BBDBF7FDBFA09'u64,
    0x3FF3400000000000'u64, 0xBFC7AB890210E000'u64, 0x3D2BDB9072534A58'u64,
    0x3FF3400000000000'u64, 0xBFC7AB890210E000'u64, 0x3D2BDB9072534A58'u64,
    0x3FF3200000000000'u64, 0xBFC6D60FE719D000'u64, 0xBD10E46AA3B2E266'u64,
    0x3FF3000000000000'u64, 0xBFC5FF3070A79000'u64, 0xBD1E9E439F105039'u64,
    0x3FF3000000000000'u64, 0xBFC5FF3070A79000'u64, 0xBD1E9E439F105039'u64,
    0x3FF2E00000000000'u64, 0xBFC526E5E3A1B000'u64, 0xBD20DE8B90075B8F'u64,
    0x3FF2C00000000000'u64, 0xBFC44D2B6CCB8000'u64, 0x3D170CC16135783C'u64,
    0x3FF2C00000000000'u64, 0xBFC44D2B6CCB8000'u64, 0x3D170CC16135783C'u64,
    0x3FF2A00000000000'u64, 0xBFC371FC201E9000'u64, 0x3CF178864D27543A'u64,
    0x3FF2800000000000'u64, 0xBFC29552F81FF000'u64, 0xBD248D301771C408'u64,
    0x3FF2600000000000'u64, 0xBFC1B72AD52F6000'u64, 0xBD2E80A41811A396'u64,
    0x3FF2600000000000'u64, 0xBFC1B72AD52F6000'u64, 0xBD2E80A41811A396'u64,
    0x3FF2400000000000'u64, 0xBFC0D77E7CD09000'u64, 0x3D0A699688E85BF4'u64,
    0x3FF2400000000000'u64, 0xBFC0D77E7CD09000'u64, 0x3D0A699688E85BF4'u64,
    0x3FF2200000000000'u64, 0xBFBFEC9131DBE000'u64, 0xBD2575545CA333F2'u64,
    0x3FF2000000000000'u64, 0xBFBE27076E2B0000'u64, 0x3D2A342C2AF0003C'u64,
    0x3FF2000000000000'u64, 0xBFBE27076E2B0000'u64, 0x3D2A342C2AF0003C'u64,
    0x3FF1E00000000000'u64, 0xBFBC5E548F5BC000'u64, 0xBD1D0C57585FBE06'u64,
    0x3FF1C00000000000'u64, 0xBFBA926D3A4AE000'u64, 0x3D253935E85BAAC8'u64,
    0x3FF1C00000000000'u64, 0xBFBA926D3A4AE000'u64, 0x3D253935E85BAAC8'u64,
    0x3FF1A00000000000'u64, 0xBFB8C345D631A000'u64, 0x3D137C294D2F5668'u64,
    0x3FF1A00000000000'u64, 0xBFB8C345D631A000'u64, 0x3D137C294D2F5668'u64,
    0x3FF1800000000000'u64, 0xBFB6F0D28AE56000'u64, 0xBD269737C93373DA'u64,
    0x3FF1600000000000'u64, 0xBFB51B073F062000'u64, 0x3D1F025B61C65E57'u64,
    0x3FF1600000000000'u64, 0xBFB51B073F062000'u64, 0x3D1F025B61C65E57'u64,
    0x3FF1400000000000'u64, 0xBFB341D7961BE000'u64, 0x3D2C5EDACCF913DF'u64,
    0x3FF1400000000000'u64, 0xBFB341D7961BE000'u64, 0x3D2C5EDACCF913DF'u64,
    0x3FF1200000000000'u64, 0xBFB16536EEA38000'u64, 0x3D147C5E768FA309'u64,
    0x3FF1000000000000'u64, 0xBFAF0A30C0118000'u64, 0x3D2D599E83368E91'u64,
    0x3FF1000000000000'u64, 0xBFAF0A30C0118000'u64, 0x3D2D599E83368E91'u64,
    0x3FF0E00000000000'u64, 0xBFAB42DD71198000'u64, 0x3D1C827AE5D6704C'u64,
    0x3FF0E00000000000'u64, 0xBFAB42DD71198000'u64, 0x3D1C827AE5D6704C'u64,
    0x3FF0C00000000000'u64, 0xBFA77458F632C000'u64, 0xBD2CFC4634F2A1EE'u64,
    0x3FF0C00000000000'u64, 0xBFA77458F632C000'u64, 0xBD2CFC4634F2A1EE'u64,
    0x3FF0A00000000000'u64, 0xBFA39E87B9FEC000'u64, 0x3CF502B7F526FEAA'u64,
    0x3FF0A00000000000'u64, 0xBFA39E87B9FEC000'u64, 0x3CF502B7F526FEAA'u64,
    0x3FF0800000000000'u64, 0xBF9F829B0E780000'u64, 0xBD2980267C7E09E4'u64,
    0x3FF0800000000000'u64, 0xBF9F829B0E780000'u64, 0xBD2980267C7E09E4'u64,
    0x3FF0600000000000'u64, 0xBF97B91B07D58000'u64, 0xBD288D5493FAA639'u64,
    0x3FF0400000000000'u64, 0xBF8FC0A8B0FC0000'u64, 0xBCDF1E7CF6D3A69C'u64,
    0x3FF0400000000000'u64, 0xBF8FC0A8B0FC0000'u64, 0xBCDF1E7CF6D3A69C'u64,
    0x3FF0200000000000'u64, 0xBF7FE02A6B100000'u64, 0xBD19E23F0DDA40E4'u64,
    0x3FF0200000000000'u64, 0xBF7FE02A6B100000'u64, 0xBD19E23F0DDA40E4'u64,
    0x3FF0000000000000'u64, 0x0000000000000000'u64, 0x0000000000000000'u64,
    0x3FF0000000000000'u64, 0x0000000000000000'u64, 0x0000000000000000'u64,
    0x3FEFC00000000000'u64, 0x3F80101575890000'u64, 0xBD10C76B999D2BE8'u64,
    0x3FEF800000000000'u64, 0x3F90205658938000'u64, 0xBD23DC5B06E2F7D2'u64,
    0x3FEF400000000000'u64, 0x3F98492528C90000'u64, 0xBD2AA0BA325A0C34'u64,
    0x3FEF000000000000'u64, 0x3FA0415D89E74000'u64, 0x3D0111C05CF1D753'u64,
    0x3FEEC00000000000'u64, 0x3FA466AED42E0000'u64, 0xBD2C167375BDFD28'u64,
    0x3FEE800000000000'u64, 0x3FA894AA149FC000'u64, 0xBD197995D05A267D'u64,
    0x3FEE400000000000'u64, 0x3FACCB73CDDDC000'u64, 0xBD1A68F247D82807'u64,
    0x3FEE200000000000'u64, 0x3FAEEA31C006C000'u64, 0xBD0E113E4FC93B7B'u64,
    0x3FEDE00000000000'u64, 0x3FB1973BD1466000'u64, 0xBD25325D560D9E9B'u64,
    0x3FEDA00000000000'u64, 0x3FB3BDF5A7D1E000'u64, 0x3D2CC85EA5DB4ED7'u64,
    0x3FED600000000000'u64, 0x3FB5E95A4D97A000'u64, 0xBD2C69063C5D1D1E'u64,
    0x3FED400000000000'u64, 0x3FB700D30AEAC000'u64, 0x3CEC1E8DA99DED32'u64,
    0x3FED000000000000'u64, 0x3FB9335E5D594000'u64, 0x3D23115C3ABD47DA'u64,
    0x3FECC00000000000'u64, 0x3FBB6AC88DAD6000'u64, 0xBD1390802BF768E5'u64,
    0x3FECA00000000000'u64, 0x3FBC885801BC4000'u64, 0x3D2646D1C65AACD3'u64,
    0x3FEC600000000000'u64, 0x3FBEC739830A2000'u64, 0xBD2DC068AFE645E0'u64,
    0x3FEC400000000000'u64, 0x3FBFE89139DBE000'u64, 0xBD2534D64FA10AFD'u64,
    0x3FEC000000000000'u64, 0x3FC1178E8227E000'u64, 0x3D21EF78CE2D07F2'u64,
    0x3FEBE00000000000'u64, 0x3FC1AA2B7E23F000'u64, 0x3D2CA78E44389934'u64,
    0x3FEBA00000000000'u64, 0x3FC2D1610C868000'u64, 0x3D039D6CCB81B4A1'u64,
    0x3FEB800000000000'u64, 0x3FC365FCB0159000'u64, 0x3CC62FA8234B7289'u64,
    0x3FEB400000000000'u64, 0x3FC4913D8333B000'u64, 0x3D25837954FDB678'u64,
    0x3FEB200000000000'u64, 0x3FC527E5E4A1B000'u64, 0x3D2633E8E5697DC7'u64,
    0x3FEAE00000000000'u64, 0x3FC6574EBE8C1000'u64, 0x3D19CF8B2C3C2E78'u64,
    0x3FEAC00000000000'u64, 0x3FC6F0128B757000'u64, 0xBD25118DE59C21E1'u64,
    0x3FEAA00000000000'u64, 0x3FC7898D85445000'u64, 0xBD1C661070914305'u64,
    0x3FEA600000000000'u64, 0x3FC8BEAFEB390000'u64, 0xBD073D54AAE92CD1'u64,
    0x3FEA400000000000'u64, 0x3FC95A5ADCF70000'u64, 0x3D07F22858A0FF6F'u64,
    0x3FEA000000000000'u64, 0x3FCA93ED3C8AE000'u64, 0xBD28724350562169'u64,
    0x3FE9E00000000000'u64, 0x3FCB31D8575BD000'u64, 0xBD0C358D4EACE1AA'u64,
    0x3FE9C00000000000'u64, 0x3FCBD087383BE000'u64, 0xBD2D4BC4595412B6'u64,
    0x3FE9A00000000000'u64, 0x3FCC6FFBC6F01000'u64, 0xBCF1EC72C5962BD2'u64,
    0x3FE9600000000000'u64, 0x3FCDB13DB0D49000'u64, 0xBD2AFF2AF715B035'u64,
    0x3FE9400000000000'u64, 0x3FCE530EFFE71000'u64, 0x3CC212276041F430'u64,
    0x3FE9200000000000'u64, 0x3FCEF5ADE4DD0000'u64, 0xBCCA211565BB8E11'u64,
    0x3FE9000000000000'u64, 0x3FCF991C6CB3B000'u64, 0x3D1BCBECCA0CDF30'u64,
    0x3FE8C00000000000'u64, 0x3FD07138604D5800'u64, 0x3CF89CDB16ED4E91'u64,
    0x3FE8A00000000000'u64, 0x3FD0C42D67616000'u64, 0x3D27188B163CEAE9'u64,
    0x3FE8800000000000'u64, 0x3FD1178E8227E800'u64, 0xBD2C210E63A5F01C'u64,
    0x3FE8600000000000'u64, 0x3FD16B5CCBACF800'u64, 0x3D2B9ACDF7A51681'u64,
    0x3FE8400000000000'u64, 0x3FD1BF99635A6800'u64, 0x3D2CA6ED5147BDB7'u64,
    0x3FE8200000000000'u64, 0x3FD214456D0EB800'u64, 0x3D0A87DEBA46BAEA'u64,
    0x3FE7E00000000000'u64, 0x3FD2BEF07CDC9000'u64, 0x3D2A9CFA4A5004F4'u64,
    0x3FE7C00000000000'u64, 0x3FD314F1E1D36000'u64, 0xBD28E27AD3213CB8'u64,
    0x3FE7A00000000000'u64, 0x3FD36B6776BE1000'u64, 0x3D116ECDB0F177C8'u64,
    0x3FE7800000000000'u64, 0x3FD3C25277333000'u64, 0x3D183B54B606BD5C'u64,
    0x3FE7600000000000'u64, 0x3FD419B423D5E800'u64, 0x3D08E436EC90E09D'u64,
    0x3FE7400000000000'u64, 0x3FD4718DC271C800'u64, 0xBD2F27CE0967D675'u64,
    0x3FE7200000000000'u64, 0x3FD4C9E09E173000'u64, 0xBD2E20891B0AD8A4'u64,
    0x3FE7000000000000'u64, 0x3FD522AE0738A000'u64, 0x3D2EBE708164C759'u64,
    0x3FE6E00000000000'u64, 0x3FD57BF753C8D000'u64, 0x3D1FADEDEE5D40EF'u64,
    0x3FE6C00000000000'u64, 0x3FD5D5BDDF596000'u64, 0xBD0A0B2A08A465DC'u64]
  ExpInvLn2N = 0x40671547652B82FE'u64    # N/ln2, N = 128
  ExpNegLn2HiN = 0xBF762E42FEFA0000'u64  # -ln2/N, high part
  ExpNegLn2LoN = 0xBD0CF79ABC9E3B3A'u64  # -ln2/N, low part
  ExpShift = 0x4338000000000000'u64      # 0x1.8p52, rounds to an integer by addition
  ExpPoly: array[4, uint64] = [  # exp polynomial, coefficients of r^2 .. r^5
    0x3FDFFFFFFFFFFDBD'u64, 0x3FC555555555543C'u64, 0x3FA55555CF172B91'u64, 0x3F81111167A4D017'u64]
  ExpTab: array[256, uint64] = [  # 128 x (tail of 2^(i/N), bits of 2^(i/N) with i<<45 taken off)
    0x0000000000000000'u64, 0x3FF0000000000000'u64,
    0x3C9B3B4F1A88BF6E'u64, 0x3FEFF63DA9FB3335'u64,
    0xBC7160139CD8DC5D'u64, 0x3FEFEC9A3E778061'u64,
    0xBC905E7A108766D1'u64, 0x3FEFE315E86E7F85'u64,
    0x3C8CD2523567F613'u64, 0x3FEFD9B0D3158574'u64,
    0xBC8BCE8023F98EFA'u64, 0x3FEFD06B29DDF6DE'u64,
    0x3C60F74E61E6C861'u64, 0x3FEFC74518759BC8'u64,
    0x3C90A3E45B33D399'u64, 0x3FEFBE3ECAC6F383'u64,
    0x3C979AA65D837B6D'u64, 0x3FEFB5586CF9890F'u64,
    0x3C8EB51A92FDEFFC'u64, 0x3FEFAC922B7247F7'u64,
    0x3C3EBE3D702F9CD1'u64, 0x3FEFA3EC32D3D1A2'u64,
    0xBC6A033489906E0B'u64, 0x3FEF9B66AFFED31B'u64,
    0xBC9556522A2FBD0E'u64, 0x3FEF9301D0125B51'u64,
    0xBC5080EF8C4EEA55'u64, 0x3FEF8ABDC06C31CC'u64,
    0xBC91C923B9D5F416'u64, 0x3FEF829AAEA92DE0'u64,
    0x3C80D3E3E95C55AF'u64, 0x3FEF7A98C8A58E51'u64,
    0xBC801B15EAA59348'u64, 0x3FEF72B83C7D517B'u64,
    0xBC8F1FF055DE323D'u64, 0x3FEF6AF9388C8DEA'u64,
    0x3C8B898C3F1353BF'u64, 0x3FEF635BEB6FCB75'u64,
    0xBC96D99C7611EB26'u64, 0x3FEF5BE084045CD4'u64,
    0x3C9AECF73E3A2F60'u64, 0x3FEF54873168B9AA'u64,
    0xBC8FE782CB86389D'u64, 0x3FEF4D5022FCD91D'u64,
    0x3C8A6F4144A6C38D'u64, 0x3FEF463B88628CD6'u64,
    0x3C807A05B0E4047D'u64, 0x3FEF3F49917DDC96'u64,
    0x3C968EFDE3A8A894'u64, 0x3FEF387A6E756238'u64,
    0x3C875E18F274487D'u64, 0x3FEF31CE4FB2A63F'u64,
    0x3C80472B981FE7F2'u64, 0x3FEF2B4565E27CDD'u64,
    0xBC96B87B3F71085E'u64, 0x3FEF24DFE1F56381'u64,
    0x3C82F7E16D09AB31'u64, 0x3FEF1E9DF51FDEE1'u64,
    0xBC3D219B1A6FBFFA'u64, 0x3FEF187FD0DAD990'u64,
    0x3C8B3782720C0AB4'u64, 0x3FEF1285A6E4030B'u64,
    0x3C6E149289CECB8F'u64, 0x3FEF0CAFA93E2F56'u64,
    0x3C834D754DB0ABB6'u64, 0x3FEF06FE0A31B715'u64,
    0x3C864201E2AC744C'u64, 0x3FEF0170FC4CD831'u64,
    0x3C8FDD395DD3F84A'u64, 0x3FEEFC08B26416FF'u64,
    0xBC86A3803B8E5B04'u64, 0x3FEEF6C55F929FF1'u64,
    0xBC924AEDCC4B5068'u64, 0x3FEEF1A7373AA9CB'u64,
    0xBC9907F81B512D8E'u64, 0x3FEEECAE6D05D866'u64,
    0xBC71D1E83E9436D2'u64, 0x3FEEE7DB34E59FF7'u64,
    0xBC991919B3CE1B15'u64, 0x3FEEE32DC313A8E5'u64,
    0x3C859F48A72A4C6D'u64, 0x3FEEDEA64C123422'u64,
    0xBC9312607A28698A'u64, 0x3FEEDA4504AC801C'u64,
    0xBC58A78F4817895B'u64, 0x3FEED60A21F72E2A'u64,
    0xBC7C2C9B67499A1B'u64, 0x3FEED1F5D950A897'u64,
    0x3C4363ED60C2AC11'u64, 0x3FEECE086061892D'u64,
    0x3C9666093B0664EF'u64, 0x3FEECA41ED1D0057'u64,
    0x3C6ECCE1DAA10379'u64, 0x3FEEC6A2B5C13CD0'u64,
    0x3C93FF8E3F0F1230'u64, 0x3FEEC32AF0D7D3DE'u64,
    0x3C7690CEBB7AAFB0'u64, 0x3FEEBFDAD5362A27'u64,
    0x3C931DBDEB54E077'u64, 0x3FEEBCB299FDDD0D'u64,
    0xBC8F94340071A38E'u64, 0x3FEEB9B2769D2CA7'u64,
    0xBC87DECCDC93A349'u64, 0x3FEEB6DAA2CF6642'u64,
    0xBC78DEC6BD0F385F'u64, 0x3FEEB42B569D4F82'u64,
    0xBC861246EC7B5CF6'u64, 0x3FEEB1A4CA5D920F'u64,
    0x3C93350518FDD78E'u64, 0x3FEEAF4736B527DA'u64,
    0x3C7B98B72F8A9B05'u64, 0x3FEEAD12D497C7FD'u64,
    0x3C9063E1E21C5409'u64, 0x3FEEAB07DD485429'u64,
    0x3C34C7855019C6EA'u64, 0x3FEEA9268A5946B7'u64,
    0x3C9432E62B64C035'u64, 0x3FEEA76F15AD2148'u64,
    0xBC8CE44A6199769F'u64, 0x3FEEA5E1B976DC09'u64,
    0xBC8C33C53BEF4DA8'u64, 0x3FEEA47EB03A5585'u64,
    0xBC845378892BE9AE'u64, 0x3FEEA34634CCC320'u64,
    0xBC93CEDD78565858'u64, 0x3FEEA23882552225'u64,
    0x3C5710AA807E1964'u64, 0x3FEEA155D44CA973'u64,
    0xBC93B3EFBF5E2228'u64, 0x3FEEA09E667F3BCD'u64,
    0xBC6A12AD8734B982'u64, 0x3FEEA012750BDABF'u64,
    0xBC6367EFB86DA9EE'u64, 0x3FEE9FB23C651A2F'u64,
    0xBC80DC3D54E08851'u64, 0x3FEE9F7DF9519484'u64,
    0xBC781F647E5A3ECF'u64, 0x3FEE9F75E8EC5F74'u64,
    0xBC86EE4AC08B7DB0'u64, 0x3FEE9F9A48A58174'u64,
    0xBC8619321E55E68A'u64, 0x3FEE9FEB564267C9'u64,
    0x3C909CCB5E09D4D3'u64, 0x3FEEA0694FDE5D3F'u64,
    0xBC7B32DCB94DA51D'u64, 0x3FEEA11473EB0187'u64,
    0x3C94ECFD5467C06B'u64, 0x3FEEA1ED0130C132'u64,
    0x3C65EBE1ABD66C55'u64, 0x3FEEA2F336CF4E62'u64,
    0xBC88A1C52FB3CF42'u64, 0x3FEEA427543E1A12'u64,
    0xBC9369B6F13B3734'u64, 0x3FEEA589994CCE13'u64,
    0xBC805E843A19FF1E'u64, 0x3FEEA71A4623C7AD'u64,
    0xBC94D450D872576E'u64, 0x3FEEA8D99B4492ED'u64,
    0x3C90AD675B0E8A00'u64, 0x3FEEAAC7D98A6699'u64,
    0x3C8DB72FC1F0EAB4'u64, 0x3FEEACE5422AA0DB'u64,
    0xBC65B6609CC5E7FF'u64, 0x3FEEAF3216B5448C'u64,
    0x3C7BF68359F35F44'u64, 0x3FEEB1AE99157736'u64,
    0xBC93091FA71E3D83'u64, 0x3FEEB45B0B91FFC6'u64,
    0xBC5DA9B88B6C1E29'u64, 0x3FEEB737B0CDC5E5'u64,
    0xBC6C23F97C90B959'u64, 0x3FEEBA44CBC8520F'u64,
    0xBC92434322F4F9AA'u64, 0x3FEEBD829FDE4E50'u64,
    0xBC85CA6CD7668E4B'u64, 0x3FEEC0F170CA07BA'u64,
    0x3C71AFFC2B91CE27'u64, 0x3FEEC49182A3F090'u64,
    0x3C6DD235E10A73BB'u64, 0x3FEEC86319E32323'u64,
    0xBC87C50422622263'u64, 0x3FEECC667B5DE565'u64,
    0x3C8B1C86E3E231D5'u64, 0x3FEED09BEC4A2D33'u64,
    0xBC91BBD1D3BCBB15'u64, 0x3FEED503B23E255D'u64,
    0x3C90CC319CEE31D2'u64, 0x3FEED99E1330B358'u64,
    0x3C8469846E735AB3'u64, 0x3FEEDE6B5579FDBF'u64,
    0xBC82DFCD978E9DB4'u64, 0x3FEEE36BBFD3F37A'u64,
    0x3C8C1A7792CB3387'u64, 0x3FEEE89F995AD3AD'u64,
    0xBC907B8F4AD1D9FA'u64, 0x3FEEEE07298DB666'u64,
    0xBC55C3D956DCAEBA'u64, 0x3FEEF3A2B84F15FB'u64,
    0xBC90A40E3DA6F640'u64, 0x3FEEF9728DE5593A'u64,
    0xBC68D6F438AD9334'u64, 0x3FEEFF76F2FB5E47'u64,
    0xBC91EEE26B588A35'u64, 0x3FEF05B030A1064A'u64,
    0x3C74FFD70A5FDDCD'u64, 0x3FEF0C1E904BC1D2'u64,
    0xBC91BDFBFA9298AC'u64, 0x3FEF12C25BD71E09'u64,
    0x3C736EAE30AF0CB3'u64, 0x3FEF199BDD85529C'u64,
    0x3C8EE3325C9FFD94'u64, 0x3FEF20AB5FFFD07A'u64,
    0x3C84E08FD10959AC'u64, 0x3FEF27F12E57D14B'u64,
    0x3C63CDAF384E1A67'u64, 0x3FEF2F6D9406E7B5'u64,
    0x3C676B2C6C921968'u64, 0x3FEF3720DCEF9069'u64,
    0xBC808A1883CCB5D2'u64, 0x3FEF3F0B555DC3FA'u64,
    0xBC8FAD5D3FFFFA6F'u64, 0x3FEF472D4A07897C'u64,
    0xBC900DAE3875A949'u64, 0x3FEF4F87080D89F2'u64,
    0x3C74A385A63D07A7'u64, 0x3FEF5818DCFBA487'u64,
    0xBC82919E2040220F'u64, 0x3FEF60E316C98398'u64,
    0x3C8E5A50D5C192AC'u64, 0x3FEF69E603DB3285'u64,
    0x3C843A59AC016B4B'u64, 0x3FEF7321F301B460'u64,
    0xBC82D52107B43E1F'u64, 0x3FEF7C97337B9B5F'u64,
    0xBC892AB93B470DC9'u64, 0x3FEF864614F5A129'u64,
    0x3C74B604603A88D3'u64, 0x3FEF902EE78B3FF6'u64,
    0x3C83C5EC519D7271'u64, 0x3FEF9A51FBC74C83'u64,
    0xBC8FF7128FD391F0'u64, 0x3FEFA4AFA2A490DA'u64,
    0xBC8DAE98E223747D'u64, 0x3FEFAF482D8E67F1'u64,
    0x3C8EC3BC41AA2008'u64, 0x3FEFBA1BEE615A27'u64,
    0x3C842B94C3A9EB32'u64, 0x3FEFC52B376BBA97'u64,
    0x3C8A64A931D185EE'u64, 0x3FEFD0765B6E4540'u64,
    0xBC8E37BAE43BE3ED'u64, 0x3FEFDBFDAD9CBE14'u64,
    0x3C77893B4D91CD9D'u64, 0x3FEFE7C1819E90D8'u64,
    0x3C5305C14160CC89'u64, 0x3FEFF3C22B8F71F1'u64]

const
  PowLogOff = 0x3FE6955500000000'u64
  PowSignBias = 0x40000'u32            # 0x800 shl 7: bit added to the exp table index to negate the result
  PowOneBits = 0x3FF0000000000000'u64
  PowInfBits = 0x7FF0000000000000'u64
  PowOflowBits = 0x7000000000000000'u64   # 0x1p769, its square overflows
  PowUflowBits = 0x1000000000000000'u64   # 0x1p-767, its square underflows

func powTop12(x: float64): uint32 {.inline.} =
  ## Sign and exponent bits.
  uint32(cast[uint64](x) shr 52)

func powLogInline(ix: uint64; tail: var float64): float64 {.inline.} =
  ## Returns y with y + tail = log(x); `ix` is the bit pattern of x, normalised
  ## in the subnormal range with the sign bit used for the exponent.
  let tmp = ix - PowLogOff
  let i = int((tmp shr 45) and 127'u64)
  let k = ashr(cast[int64](tmp), 52)
  let iz = ix - (tmp and 0xFFF0000000000000'u64)
  let z = cast[float64](iz)
  let kd = float64(k)

  # log(x) = k*Ln2 + log(c) + log1p(z/c-1).
  let invc = cast[float64](PowLogTab[3 * i])
  let logc = cast[float64](PowLogTab[3 * i + 1])
  let logctail = cast[float64](PowLogTab[3 * i + 2])

  # 1/c is j/N or j/N/2 with an integer j in [N,2N) and |z/c - 1| < 1/N, so
  # r = z/c - 1 is exactly representable. Split z such that rhi, rlo and
  # rhi*rhi are exact and |rlo| <= |r|.
  let zhi = cast[float64]((iz + 0x80000000'u64) and 0xFFFFFFFF00000000'u64)
  let zlo = z - zhi
  let rhi = zhi * invc - 1.0
  let rlo = zlo * invc
  let r = rhi + rlo

  # k*Ln2 + log(c) + r.
  let t1 = kd * cast[float64](PowLn2Hi) + logc
  let t2 = t1 + r
  let lo1 = kd * cast[float64](PowLn2Lo) + logctail
  let lo2 = t1 - t2 + r

  let a0 = cast[float64](PowLogPoly[0])    # -0.5
  let ar = a0 * r
  let ar2 = r * ar
  let ar3 = r * ar2
  # k*Ln2 + log(c) + r + A[0]*r*r.
  let arhi = a0 * rhi
  let arhi2 = rhi * arhi
  let hi = t2 + arhi2
  let lo3 = rlo * (ar + arhi)
  let lo4 = t2 - hi + arhi2
  # p = log1p(r) - r - A[0]*r*r.
  let p = ar3 * (cast[float64](PowLogPoly[1]) + r * cast[float64](PowLogPoly[2]) +
    ar2 * (cast[float64](PowLogPoly[3]) + r * cast[float64](PowLogPoly[4]) +
      ar2 * (cast[float64](PowLogPoly[5]) + r * cast[float64](PowLogPoly[6]))))
  let lo = lo1 + lo2 + lo3 + lo4 + p
  let y = hi + lo
  tail = hi - y + lo
  y

func powXflow(sign: uint32; y, finite: float64): float64 =
  ## +-y*y for an overflow (y = 2^769) or an underflow (y = 2^-767), computed
  ## at run time as musl's `__math_xflow` does, so that a directed rounding
  ## mode gets the largest finite value or the smallest subnormal where it
  ## should. `finite * 0.0` is a zero no compiler folds away; it stands in for
  ## the C source's `fp_barrier`.
  let t = y + finite * 0.0
  (if sign != 0'u32: -t else: t) * t

func powSpecialCase(tmp: float64; sbitsIn, ki: uint64): float64 =
  ## scale*(1+tmp) where the result may overflow or underflow. `sbitsIn` is the
  ## bit pattern of scale with an exponent that may have run into the sign bit.
  var sbits = sbitsIn
  if (ki and 0x80000000'u64) == 0'u64:
    # k > 0, the exponent of scale might have overflowed by <= 460.
    sbits = sbits - (1009'u64 shl 52)
    let scale = cast[float64](sbits)
    return cast[float64](0x7F00000000000000'u64) * (scale + scale * tmp)   # 2^1009
  # k < 0, need special care in the subnormal range.
  sbits = sbits + (1022'u64 shl 52)
  let scale = cast[float64](sbits)
  var y = scale + scale * tmp
  if abs(y) < 1.0:
    # Round y to the right precision before scaling it into the subnormal
    # range, to avoid a double rounding.
    var one = 1.0
    if y < 0.0: one = -1.0
    var lo = scale - y + scale * tmp
    let hi = one + y
    lo = one - hi + y + lo
    y = (hi + lo) - one
    # Fix the sign of 0.
    if y == 0.0:
      y = cast[float64](sbits and 0x8000000000000000'u64)
  cast[float64](0x0010000000000000'u64) * y   # 2^-1022

func powExpInline(x, xtail: float64; signBias: uint32): float64 {.inline.} =
  ## sign*exp(x+xtail) where |xtail| < 2^-8/N and |xtail| <= |x|.
  var abstop = powTop12(x) and 0x7ff'u32
  if abstop - 0x3c9'u32 >= 0x408'u32 - 0x3c9'u32:   # |x| < 2^-54 or |x| >= 512
    if abstop - 0x3c9'u32 >= 0x80000000'u32:
      # Tiny x; 0 is a common input.
      let one = 1.0 + x
      return if signBias != 0'u32: -one else: one
    if abstop >= 0x409'u32:   # |x| >= 1024; inf and nan are already handled
      if (cast[uint64](x) shr 63) != 0'u64:
        return powXflow(signBias, cast[float64](PowUflowBits), x)
      else:
        return powXflow(signBias, cast[float64](PowOflowBits), x)
    # Large x is special cased below.
    abstop = 0'u32

  # exp(x) = 2^(k/N) * exp(r), with exp(r) in [2^(-1/2N),2^(1/2N)].
  # x = ln2/N*k + r, with int k and r in [-ln2/2N, ln2/2N].
  let z = cast[float64](ExpInvLn2N) * x
  let shift = cast[float64](ExpShift)
  let t = z + shift
  let ki = cast[uint64](t)
  when defined(i386):
    # x87 keeps `t` at 80 bits, so `t - shift` would not be rounded (the same
    # case as `reduceQuarter` in trig.nim). The stored bits are rounded and
    # hold k in two's complement below the bits of `shift`.
    let kd = float64(cast[int64](ki - ExpShift))
  else:
    let kd = t - shift
  var r = x + kd * cast[float64](ExpNegLn2HiN) + kd * cast[float64](ExpNegLn2LoN)
  # The code assumes 2^-200 < |xtail| < 2^-8/N.
  r = r + xtail
  # 2^(k/N) ~= scale * (1 + tail).
  let idx = 2 * int(ki and 127'u64)
  let top = (ki + uint64(signBias)) shl 45
  let tail = cast[float64](ExpTab[idx])
  # This is only a valid scale when -1023*N < k < 1024*N.
  let sbits = ExpTab[idx + 1] + top
  # exp(x) = 2^(k/N) * exp(r) ~= scale + scale * (tail + exp(r) - 1).
  let r2 = r * r
  let tmp = tail + r + r2 * (cast[float64](ExpPoly[0]) + r * cast[float64](ExpPoly[1])) +
    r2 * r2 * (cast[float64](ExpPoly[2]) + r * cast[float64](ExpPoly[3]))
  if abstop == 0'u32:
    return powSpecialCase(tmp, sbits, ki)
  let scale = cast[float64](sbits)
  # tmp == 0 or |tmp| > 2^-200 and scale > 2^-739, so no spurious underflow.
  scale + scale * tmp

func powCheckInt(iy: uint64): int {.inline.} =
  ## 0 if not an integer, 1 if an odd integer, 2 if an even integer. `iy` is the
  ## bit pattern of a non-zero finite value.
  let e = int((iy shr 52) and 0x7ff'u64)
  if e < 0x3ff: return 0
  if e > 0x3ff + 52: return 2
  let bit = 1'u64 shl (0x3ff + 52 - e)
  if (iy and (bit - 1'u64)) != 0'u64: return 0
  if (iy and bit) != 0'u64: return 1
  2

func powZeroInfNan(i: uint64): bool {.inline.} =
  ## True for the bit pattern of 0, infinity or nan.
  (i shl 1) - 1'u64 >= (PowInfBits shl 1) - 1'u64

func pow*(x, y: float64): float64 =
  ## Port of the Arm Optimized Routines pow (musl `src/math/pow.c`).
  var signBias = 0'u32
  var ix = cast[uint64](x)
  let iy = cast[uint64](y)
  var topx = powTop12(x)
  let topy = powTop12(y)
  # Exact shortcuts, kept from the fdlibm port this replaces (the C source has
  # none): for these exponents the result is one correctly rounded operation.
  if (iy and 0x000FFFFFFFFFFFFF'u64) == 0'u64:   # y is 0, a power of two or infinite
    if iy == PowOneBits: return x
    if iy == 0xBFF0000000000000'u64: return 1.0 / x
    if iy == 0x4000000000000000'u64: return x * x
    if iy == 0x3FE0000000000000'u64 and (ix shr 63) == 0'u64: return sqrt(x)
  if topx - 0x001'u32 >= 0x7ff'u32 - 0x001'u32 or
      (topy and 0x7ff'u32) - 0x3be'u32 >= 0x43e'u32 - 0x3be'u32:
    # If |y| > 1075 * ln2 * 2^53 ~= 0x1.749p62 then pow(x,y) = inf/0 and if
    # |y| < 2^-54 / 1075 ~= 0x1.e7b6p-65 then pow(x,y) = +-1.
    # Special cases: (x < 0x1p-1022 or inf or nan) or
    # (|y| < 0x1p-65 or |y| >= 0x1p63 or nan).
    if powZeroInfNan(iy):
      if (iy shl 1) == 0'u64: return 1.0
      if ix == PowOneBits: return 1.0
      if (ix shl 1) > (PowInfBits shl 1) or (iy shl 1) > (PowInfBits shl 1):
        return x + y
      if (ix shl 1) == (PowOneBits shl 1): return 1.0
      if ((ix shl 1) < (PowOneBits shl 1)) == ((iy shr 63) == 0'u64):
        return 0.0   # |x|<1 && y==inf or |x|>1 && y==-inf.
      return y * y
    if powZeroInfNan(ix):
      var x2 = x * x
      if (ix shr 63) != 0'u64 and powCheckInt(iy) == 1:
        x2 = -x2
      return if (iy shr 63) != 0'u64: 1.0 / x2 else: x2
    # Here x and y are non-zero finite.
    if (ix shr 63) != 0'u64:
      # Finite x < 0.
      let yint = powCheckInt(iy)
      if yint == 0: return (x - x) / (x - x)
      if yint == 1: signBias = PowSignBias
      ix = ix and 0x7fffffffffffffff'u64
      topx = topx and 0x7ff'u32
    if (topy and 0x7ff'u32) - 0x3be'u32 >= 0x43e'u32 - 0x3be'u32:
      # signBias == 0 here because y is not odd.
      if ix == PowOneBits: return 1.0
      if (topy and 0x7ff'u32) < 0x3be'u32:
        # |y| < 2^-65, x^y ~= 1 + y*log(x).
        return if ix > PowOneBits: 1.0 + y else: 1.0 - y
      return if (ix > PowOneBits) == (topy < 0x800'u32): powXflow(0'u32, cast[float64](PowOflowBits), y)
             else: powXflow(0'u32, cast[float64](PowUflowBits), y)
    if topx == 0'u32:
      # Normalize subnormal x so exponent becomes negative.
      ix = cast[uint64](x * cast[float64](0x4330000000000000'u64))   # x * 2^52
      ix = ix and 0x7fffffffffffffff'u64
      ix = ix - (52'u64 shl 52)

  var lo = 0.0
  let hi = powLogInline(ix, lo)
  # y*log(x) as ehi + elo, with y and log(x) split at 27 bits.
  let yhi = cast[float64](iy and 0xFFFFFFFFF8000000'u64)
  let ylo = y - yhi
  let lhi = cast[float64](cast[uint64](hi) and 0xFFFFFFFFF8000000'u64)
  let llo = hi - lhi + lo
  let ehi = yhi * lhi
  let elo = ylo * lhi + y * llo   # |elo| < |ehi| * 2^-25.
  powExpInline(ehi, elo, signBias)

# ============================================================================
# HYPOT Implementation
# ============================================================================
# origin: core-math/src/binary64/hypot/hypot.c
# Copyright (c) 2022 Alexei Sibidanov.
# Ported to Rust in 2025, TG
# Approximate CORE-MATH commit: 8ea8ea35c518
#
# Euclidian distance via the pythagorean theorem (`√(x2 + y2)`).
#
# Per IEEE 754-2019:
#
# - Domain: `[−∞, +∞] × [−∞, +∞]`
# - `hypot(±0, ±0)` is +0
# - `hypot(±∞, qNaN)` is +∞
# - `hypot(qNaN, ±∞)` is +∞.
# - May raise overflow or underflow

func hypot*(x, y: float32): float32 =
  ## Euclidean distance (hypotenuse) for f32.
  if classify(x) in {fcInf, fcNegInf} or classify(y) in {fcInf, fcNegInf}:
    return float32(Inf)
  if x.isNaN or y.isNaN:
    return x + y

  let ax = float64(x.abs)
  let ay = float64(y.abs)
  let large = max(ax, ay)
  let small = min(ax, ay)
  if large == 0.0:
    return 0'f32
  let ratio = small / large
  float32(large * sqrt(1.0 + ratio * ratio))

func hypot*(x, y: float64): float64 =
  ## Euclidean distance (hypotenuse) for f64.
  if classify(x) in {fcInf, fcNegInf} or classify(y) in {fcInf, fcNegInf}:
    return Inf
  if x.isNaN or y.isNaN:
    return x + y

  let ax = x.abs
  let ay = y.abs
  let large = max(ax, ay)
  let small = min(ax, ay)
  if large == 0.0:
    return 0.0
  let ratio = small / large
  large * sqrt(1.0 + ratio * ratio)
