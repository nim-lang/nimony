## These implementations are ported from the Rust compiler-builtins libm library.
## Original sources:
##   - sqrt: musl src/math/sqrt.c (direct port, correctly rounded)
##   - cbrt (f32): FreeBSD /usr/src/lib/msun/src/s_cbrtf.c
##   - cbrt (f64): core-math/src/binary64/cbrt/cbrt.c (Copyright (c) 2021-2022 Alexei Sibidanov)
##   - pow (f32): FreeBSD /usr/src/lib/msun/src/e_powf.c (Conversion to float by Ian Lance Taylor, Cygnus Support)
##   - pow (f64): FreeBSD /usr/src/lib/msun/src/e_pow.c (Copyright (C) 2004 by Sun Microsystems, Inc.);
##     its last step, 2^(y*log2(x)), follows musl src/math/pow.c (Copyright (c) 2018, Arm Limited; MIT)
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
# POW Implementation
# ============================================================================
# origin: FreeBSD /usr/src/lib/msun/src/e_powf.c (f32)
# origin: FreeBSD /usr/src/lib/msun/src/e_pow.c (f64)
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
# The f64 version leaves e_pow.c in two places. Step 3 splits y*log2(x) as
# n + j/32 + q with |q| <= 1/64 and takes 2**(j/32) from a table, as musl's
# pow.c does: exp(y'*log2) without a table cost up to 0.33 ulp on top of the
# rounding. And an x in [1 - 2**-21, 1 + 2**-20) with |y| > 2**31 takes the
# general path: e_pow.c has a short series for log2(x) there whose product
# ivln2_h*t is not exact, which put the result off by hundreds of ulp (the
# 636 ulp listed for the pow of OpenLibm and FreeBSD in Gladman, Innocente,
# Mather and Zimmermann, "Accuracy of Mathematical Functions in Single,
# Double, Double Extended, and Quadruple Precision", August 2025).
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

const BP_F64: array[2, float64] = [1.0, 1.5]
const DP_H_F64: array[2, float64] = [0.0, 5.84962487220764160156e-01]
const DP_L_F64: array[2, float64] = [0.0, 1.35003920212974897128e-08]
const TWO53 = 9007199254740992.0
const HUGE_F64 = 1.0e300
const TINY_F64 = 1.0e-300
const L1_F64 = 5.99999999999994648725e-01
const L2_F64 = 4.28571428578550184252e-01
const L3_F64 = 3.33333329818377432918e-01
const L4_F64 = 2.72728123808534006489e-01
const L5_F64 = 2.30660745775561754067e-01
const L6_F64 = 2.06975017800338417784e-01
const LG2_F64 = 6.93147180559945286227e-01
const LG2_H_F64 = 6.93147182464599609375e-01
const LG2_L_F64 = -1.90465429995776804525e-09
const CP_F64 = 9.61796693925975554329e-01
const CP_H_F64 = 9.61796700954437255859e-01
const CP_L_F64 = -7.02846165095275826516e-09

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
    # |y| > 2^27: overflow or underflow unless x is close to 1. The lower limit
    # is 1 - 12*2^-24, not the 1 - 8*2^-24 of e_powf.c: for a |y| just above
    # 2^27 the result is in range while |x - 1| < 150*ln(2)/2^27 = 12.99*2^-24.
    if ix < 0x3f7ffff4'i32: return if hy < 0: sn * HUGE_F32 * HUGE_F32 else: sn * TINY_F32 * TINY_F32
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

func powLowWord(x: float64): uint32 {.inline.} =
  cast[uint32](cast[uint64](x) and 0xffffffff'u64)

func powHighWord(x: float64): uint32 {.inline.} =
  cast[uint32](cast[uint64](x) shr 32)

func powWithLowWord(x: float64, low: uint32): float64 {.inline.} =
  cast[float64]((cast[uint64](x) and 0xffffffff00000000'u64) or uint64(low))

func powWithHighWord(x: float64, high: uint32): float64 {.inline.} =
  cast[float64]((cast[uint64](x) and 0xffffffff'u64) or (uint64(high) shl 32))

# 2^(j/32) = H[j] * (1 + T[j]) for j = 0 .. 31, as the pairs T[j] and the bits
# of H[j] with j shl 47 taken off: adding (32*k + j) shl 47 to them sets the
# exponent to k.
const Exp2Tab: array[64, uint64] = [
  0x0000000000000000'u64, 0x3FF0000000000000'u64,
  0x3C8CD2523567F613'u64, 0x3FEFD9B0D3158574'u64,
  0x3C979AA65D837B6D'u64, 0x3FEFB5586CF9890F'u64,
  0xBC9556522A2FBD0E'u64, 0x3FEF9301D0125B51'u64,
  0xBC801B15EAA59348'u64, 0x3FEF72B83C7D517B'u64,
  0x3C9AECF73E3A2F60'u64, 0x3FEF54873168B9AA'u64,
  0x3C968EFDE3A8A894'u64, 0x3FEF387A6E756238'u64,
  0x3C82F7E16D09AB31'u64, 0x3FEF1E9DF51FDEE1'u64,
  0x3C834D754DB0ABB6'u64, 0x3FEF06FE0A31B715'u64,
  0xBC924AEDCC4B5068'u64, 0x3FEEF1A7373AA9CB'u64,
  0x3C859F48A72A4C6D'u64, 0x3FEEDEA64C123422'u64,
  0x3C4363ED60C2AC11'u64, 0x3FEECE086061892D'u64,
  0x3C7690CEBB7AAFB0'u64, 0x3FEEBFDAD5362A27'u64,
  0xBC78DEC6BD0F385F'u64, 0x3FEEB42B569D4F82'u64,
  0x3C9063E1E21C5409'u64, 0x3FEEAB07DD485429'u64,
  0xBC8C33C53BEF4DA8'u64, 0x3FEEA47EB03A5585'u64,
  0xBC93B3EFBF5E2228'u64, 0x3FEEA09E667F3BCD'u64,
  0xBC781F647E5A3ECF'u64, 0x3FEE9F75E8EC5F74'u64,
  0xBC7B32DCB94DA51D'u64, 0x3FEEA11473EB0187'u64,
  0xBC9369B6F13B3734'u64, 0x3FEEA589994CCE13'u64,
  0x3C8DB72FC1F0EAB4'u64, 0x3FEEACE5422AA0DB'u64,
  0xBC5DA9B88B6C1E29'u64, 0x3FEEB737B0CDC5E5'u64,
  0x3C71AFFC2B91CE27'u64, 0x3FEEC49182A3F090'u64,
  0xBC91BBD1D3BCBB15'u64, 0x3FEED503B23E255D'u64,
  0x3C8C1A7792CB3387'u64, 0x3FEEE89F995AD3AD'u64,
  0xBC68D6F438AD9334'u64, 0x3FEEFF76F2FB5E47'u64,
  0x3C736EAE30AF0CB3'u64, 0x3FEF199BDD85529C'u64,
  0x3C676B2C6C921968'u64, 0x3FEF3720DCEF9069'u64,
  0x3C74A385A63D07A7'u64, 0x3FEF5818DCFBA487'u64,
  0xBC82D52107B43E1F'u64, 0x3FEF7C97337B9B5F'u64,
  0xBC8FF7128FD391F0'u64, 0x3FEFA4AFA2A490DA'u64,
  0x3C8A64A931D185EE'u64, 0x3FEFD0765B6E4540'u64
]
const E2_F64 = 0.5   # 1/2!
const E3_F64 = 0.16666666666666666   # 1/3!
const E4_F64 = 0.041666666666666664   # 1/4!
const E5_F64 = 0.008333333333333333   # 1/5!
const E6_F64 = 0.001388888888888889   # 1/6!
const E7_F64 = 0.0001984126984126984   # 1/7!

func powExp2Special(tmp: float64; sbits: uint64; big: bool): float64 =
  ## scale*(1+tmp) for a result near or beyond the ends of the range;
  ## `specialcase` of musl's pow.c.
  if big:
    let scale = cast[float64](sbits - (1009'u64 shl 52))
    return cast[float64](0x7F00000000000000'u64) * (scale + scale * tmp)   # 2^1009
  let low = sbits + (1022'u64 shl 52)
  let scale = cast[float64](low)
  var y = scale + scale * tmp
  if abs(y) < 1.0:
    # Round y at the precision of the subnormal result before scaling it
    # down, so that it is rounded once.
    let one = if y < 0.0: -1.0 else: 1.0
    var lo = scale - y + scale * tmp
    let hi = one + y
    lo = one - hi + y + lo
    y = (hi + lo) - one
    if y == 0.0:   # keep the sign of a zero
      y = cast[float64](low and 0x8000000000000000'u64)
  cast[float64](0x0010000000000000'u64) * y   # 2^-1022

func powExp2(pH, pL, sn: float64): float64 {.inline.} =
  ## sn * 2^(pH + pL) for sn = 1 or -1, |pL| much smaller than |pH|.
  let z = pL + pH
  if not (abs(z) < 1100.0):
    return if z > 0.0: sn * HUGE_F64 * HUGE_F64 else: sn * TINY_F64 * TINY_F64
  # z = k + j/32 + q with |q| <= 1/64; ki = 32*k + j. The conversion truncates,
  # so the offset makes it round to nearest without a branch on the sign.
  let ki = int32(z * 32.0 + 35200.5) - 35200'i32
  let qH = pH - float64(ki) * 0.03125   # exact
  # r = q * ln2 in two pieces.
  let t = powWithLowWord(pL + qH, 0'u32)
  let u = t * LG2_H_F64
  let v = (pL - (t - qH)) * LG2_F64 + t * LG2_L_F64
  let r = u + v
  let r2 = r * r
  let j = int(ki and 31'i32)
  # 2^z = scale * (1 + tmp), scale = sn * 2^k * H[j], tmp = T[j] + exp(r) - 1.
  let tmp = cast[float64](Exp2Tab[2 * j]) + v + u +
    r2 * ((E2_F64 + r * E3_F64) + r2 * ((E4_F64 + r * E5_F64) + r2 * (E6_F64 + r * E7_F64)))
  let sbits = Exp2Tab[2 * j + 1] + (cast[uint64](int64(ki)) shl 47) +
    (cast[uint64](sn) and 0x8000000000000000'u64)
  if ki < -30720'i32 or ki >= 32736'i32:
    # k > 1022, or k < -960: from about k = -1015 down `scale * tmp` is
    # subnormal and loses bits that count; -960 leaves a margin.
    return powExp2Special(tmp, sbits, ki > 0'i32)
  let scale = cast[float64](sbits)
  scale + scale * tmp

func pow*(x, y: float64): float64 =
  ## Port of FreeBSD msun e_pow.c (fdlibm).
  var t1, t2: float64
  let hx = cast[int32](powHighWord(x))
  let lx = powLowWord(x)
  let hy = cast[int32](powHighWord(y))
  let ly = powLowWord(y)
  var ix = hx and 0x7fffffff'i32
  let iy = hy and 0x7fffffff'i32
  var yisint, k, j: int32

  if (cast[uint32](iy) or ly) == 0'u32: return 1.0
  if hx == 0x3ff00000'i32 and lx == 0'u32: return 1.0
  if ix > 0x7ff00000'i32 or (ix == 0x7ff00000'i32 and lx != 0'u32) or
     iy > 0x7ff00000'i32 or (iy == 0x7ff00000'i32 and ly != 0'u32):
    return x + y

  yisint = 0
  if hx < 0:
    if iy >= 0x43400000'i32:
      yisint = 2
    elif iy >= 0x3ff00000'i32:
      k = (iy shr 20) - 0x3ff
      if k > 20:
        j = cast[int32](ly shr (52 - k))
        if (j shl (52 - k)) == cast[int32](ly):
          yisint = 2 - (j and 1)
      elif ly == 0'u32:
        j = iy shr (20 - k)
        if (j shl (20 - k)) == iy:
          yisint = 2 - (j and 1)

  if ix == 0 and lx == 0'u32 and hx < 0:
    if hy < 0:
      return if yisint == 1: -Inf else: Inf
    return if yisint == 1: cast[float64](0x8000000000000000'u64) else: 0.0

  if ly == 0'u32:
    if iy == 0x7ff00000'i32:
      if ((ix - 0x3ff00000'i32) or cast[int32](lx)) == 0:
        return 1.0
      if ix >= 0x3ff00000'i32:
        return if hy >= 0: y else: 0.0
      return if hy >= 0: 0.0 else: -y
    if iy == 0x3ff00000'i32:
      return if hy >= 0: x else: 1.0 / x
    if hy == 0x40000000'i32:
      return x * x
    if hy == 0x3fe00000'i32 and hx >= 0:
      return sqrt(x)

  var ax = x.abs
  if lx == 0'u32 and (ix == 0x7ff00000'i32 or ix == 0 or ix == 0x3ff00000'i32):
    var z = ax
    if hy < 0: z = 1.0 / z
    if hx < 0:
      if ((ix - 0x3ff00000'i32) or yisint) == 0:
        z = (z - z) / (z - z)
      elif yisint == 1:
        z = cast[float64](cast[uint64](z) xor 0x8000000000000000'u64)
    return z

  var sn = 1.0
  if hx < 0:
    if yisint == 0: return (x - x) / (x - x)
    if yisint == 1: sn = -1.0

  if iy > 0x41e00000'i32 and (iy > 0x43f00000'i32 or ix < 0x3fefffff'i32 or ix > 0x3ff00000'i32):
    # |y| > 2^31 and x is not within 2^-20 of 1, or |y| > 2^64: overflow or
    # underflow. The x that are left take the general path (see above).
    return if (ix < 0x3ff00000'i32) == (hy < 0): sn * HUGE_F64 * HUGE_F64 else: sn * TINY_F64 * TINY_F64
  else:
    var n: int32 = 0
    if ix < 0x00100000'i32:
      ax *= TWO53
      n -= 53
      ix = cast[int32](powHighWord(ax))
    n += (ix shr 20) - 0x3ff
    j = ix and 0x000fffff'i32
    ix = j or 0x3ff00000'i32
    var interval: int32
    if j <= 0x3988e'i32:
      interval = 0
    elif j < 0xbb67a'i32:
      interval = 1
    else:
      interval = 0
      n += 1
      ix -= 0x00100000'i32
    ax = powWithHighWord(ax, cast[uint32](ix))

    let bp = BP_F64[interval]
    let u = ax - bp
    let v = 1.0 / (ax + bp)
    let ss = u * v
    let sH = powWithLowWord(ss, 0'u32)
    let tHbits = ((cast[uint32](ix) shr 1) or 0x20000000'u32) + 0x00080000'u32 + (cast[uint32](interval) shl 18)
    let tH = cast[float64](uint64(tHbits) shl 32)
    let tL = ax - (tH - bp)
    let sL = v * ((u - sH * tH) - sH * tL)
    let s2 = ss * ss
    var r = s2 * s2 * (L1_F64 + s2 * (L2_F64 + s2 * (L3_F64 + s2 * (L4_F64 + s2 * (L5_F64 + s2 * L6_F64)))))
    r += sL * (sH + ss)
    let s2h = sH * sH
    let tH2 = powWithLowWord(3.0 + s2h + r, 0'u32)
    let tL2 = r - ((tH2 - 3.0) - s2h)
    let u2 = sH * tH2
    let v2 = sL * tH2 + tL2 * ss
    let pH = powWithLowWord(u2 + v2, 0'u32)
    let pL = v2 - (pH - u2)
    let zH = CP_H_F64 * pH
    let zL = CP_L_F64 * pH + pL * CP_F64 + DP_L_F64[interval]
    let nf = float64(n)
    t1 = powWithLowWord(((zH + zL) + DP_H_F64[interval]) + nf, 0'u32)
    t2 = zL - (((t1 - nf) - DP_H_F64[interval]) - zH)

  let y1 = powWithLowWord(y, 0'u32)
  let pL = (y - y1) * t1 + y * t2
  let pH = y1 * t1
  powExp2(pH, pL, sn)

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
