## `addFloat`: the shortest decimal that reads back as the same float.
## The hashes were computed with the writer that had a full table of powers.

import std/[assertions, parseutils]
include std/system/pow5

func str(x: float): string =
  result = ""
  result.addFloat x

func str(x: float32): string =
  result = ""
  result.addFloat x

func hash(h: uint64; s: string): uint64 =
  ## FNV-1a
  result = h
  for c in s: result = (result xor uint64(ord(c))) * 0x100000001B3'u64

func next(seed: var uint64): uint64 =
  seed = seed xor (seed shl 13)
  seed = seed xor (seed shr 7)
  seed = seed xor (seed shl 17)
  result = seed

func readsBack(s: string; bits: uint64): bool =
  var x = 0.0
  result = parseFloat(s, x) == s.len and cast[uint64](x) == bits

func readsBack32(s: string; bits: uint32): bool =
  var x = 0.0'f32
  result = parseFloat(s, x) == s.len and cast[uint32](x) == bits

const Fnv = 0xCBF29CE484222325'u64

block:
  assert str(0.1) == "0.1"
  assert str(1e23) == "1e+23"
  assert str(9007199254740993.0) == "9007199254740992.0"
  assert str(5e-324) == "5e-324"
  assert str(2.2250738585072014e-308) == "2.2250738585072014e-308"
  assert str(1.7976931348623157e308) == "1.7976931348623157e+308"
  assert str(0.1'f32) == "0.1"
  assert str(1e-45'f32) == "1e-45"
  assert str(3.4028235e38'f32) == "3.4028235e+38"

block: # every binary exponent of a float64, so every power of ten
  var h = Fnv
  var seed = 88172645463325252'u64
  for e in 0'u64 .. 2046'u64:
    for i in 0 ..< 5:
      let m = if i == 0: 0'u64 elif i == 1: 0xFFFFFFFFFFFFF'u64 else: next(seed) shr 12
      let bits = (e shl 52) or m
      let s = str(cast[float](bits))
      assert readsBack(s, bits)
      h = hash(h, s)
  assert h == 0xC72184CC9A3446F1'u64

block: # multiples of 5^k: ties and interval ends that are exact
  var h = Fnv
  var seed = 88172645463325252'u64
  var p = 1'u64
  for k in 0 .. 22:
    for i in 0 ..< 60:
      let m = p * (next(seed) mod ((1'u64 shl 53) div p) + 1'u64)
      let bits = cast[uint64](float(m)) + ((next(seed) mod 90'u64) shl 52)
      let s = str(cast[float](bits))
      assert readsBack(s, bits)
      h = hash(h, s)
    p = p * 5'u64
  assert h == 0x949D0A75E2153934'u64

block: # an end of the interval, m +- 1/2, is a multiple of 5^k
  var h = Fnv
  var seed = 88172645463325252'u64
  var p = 1'u64
  for k in 0 .. 22:
    for e in 0'u64 .. 90'u64:           # m * 2^e
      for i in 0 .. 3:
        # an odd multiple of p in 2^53 .. 2^54, if there is one
        let j = ((1'u64 shl 53) + (next(seed) shr 11)) div p
        let twice = p * (if (j and 1) == 0: j + 1 else: j)
        let m = (if (i and 1) == 0: twice - 1 else: twice + 1) div 2
        if m >= (1'u64 shl 52) and m < (1'u64 shl 53):
          let bits = ((e + 1075) shl 52) or (m and 0xFFFFFFFFFFFFF'u64)
          let s = str(cast[float](bits))
          assert readsBack(s, bits)
          h = hash(h, s)
    p = p * 5'u64
  assert h == 0xF12887023E2DAEE3'u64

block: # every binary exponent of a float32
  var h = Fnv
  var seed = 88172645463325252'u64
  for e in 0'u32 .. 254'u32:
    for i in 0 ..< 12:
      let m = if i == 0: 0'u32 elif i == 1: 0x7FFFFF'u32 else: uint32(next(seed) shr 41)
      let bits = (e shl 23) or m
      let s = str(cast[float32](bits))
      assert readsBack32(s, bits)
      h = hash(h, s)
  assert h == 0x538A0615D2A4E5FA'u64

block: # the powers themselves, against exact integers: a wrong last bit hardly
       # ever shows in the text
  var h = Fnv
  for q in MinPow5 .. MaxPow5:
    var hi = 0'u64
    var lo = 0'u64
    pow5(q, hi, lo)
    h = (h xor hi) * 0x100000001B3'u64
    h = (h xor lo) * 0x100000001B3'u64
  assert h == 0x6DAAC90F1366EF95'u64
