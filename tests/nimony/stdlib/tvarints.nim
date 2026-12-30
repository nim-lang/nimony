import std/[assertions, varints]

func roundtrip(x: uint64) =
  var buf: array[maxVarIntLen, byte] = default(array[maxVarIntLen, byte])
  let n = writeVu64(buf, x)
  assert n >= 1 and n <= maxVarIntLen
  var got: uint64 = 0
  let m = readVu64(buf, got)
  assert m == n, "byte count mismatch"
  assert got == x, "value mismatch"

block: # boundary values across every varint width
  roundtrip(0'u64)
  roundtrip(240'u64)
  roundtrip(241'u64)
  roundtrip(2287'u64)
  roundtrip(2288'u64)
  roundtrip(67823'u64)
  roundtrip(67824'u64)
  roundtrip(16777215'u64)
  roundtrip(16777216'u64)
  roundtrip(0xffffffff'u64)
  roundtrip(0x1_0000_0000'u64)
  roundtrip(0xff_ffff_ffff'u64)
  roundtrip(0xffff_ffff_ffff'u64)
  roundtrip(0xff_ffff_ffff_ffff'u64)
  roundtrip(high(uint64))

block: # exact byte-length expectations
  var buf: array[maxVarIntLen, byte] = default(array[maxVarIntLen, byte])
  assert writeVu64(buf, 240'u64) == 1
  assert writeVu64(buf, 2287'u64) == 2
  assert writeVu64(buf, 67823'u64) == 3
  assert writeVu64(buf, 16777215'u64) == 4
  assert writeVu64(buf, 0xffffffff'u64) == 5
  assert writeVu64(buf, high(uint64)) == 9

block: # zigzag exact mapping, inverse, and compact varint width for negative values
  assert encodeZigzag(0) == 0'u64
  assert encodeZigzag(-1) == 1'u64
  assert encodeZigzag(1) == 2'u64
  assert encodeZigzag(-2) == 3'u64
  assert encodeZigzag(2) == 4'u64
  assert encodeZigzag(-64) == 127'u64
  assert encodeZigzag(64) == 128'u64
  assert encodeZigzag(-120) == 239'u64
  assert encodeZigzag(120) == 240'u64
  assert encodeZigzag(high(int64)) == 0xFFFF_FFFF_FFFF_FFFE'u64
  assert encodeZigzag(low(int64)) == 0xFFFF_FFFF_FFFF_FFFF'u64

  assert decodeZigzag(0'u64) == 0
  assert decodeZigzag(1'u64) == -1
  assert decodeZigzag(2'u64) == 1
  assert decodeZigzag(3'u64) == -2
  assert decodeZigzag(4'u64) == 2
  assert decodeZigzag(127'u64) == -64
  assert decodeZigzag(128'u64) == 64
  assert decodeZigzag(239'u64) == -120
  assert decodeZigzag(240'u64) == 120
  assert decodeZigzag(0xFFFF_FFFF_FFFF_FFFE'u64) == high(int64)
  assert decodeZigzag(0xFFFF_FFFF_FFFF_FFFF'u64) == low(int64)

  assert decodeZigzag(encodeZigzag(0)) == 0
  assert decodeZigzag(encodeZigzag(1)) == 1
  assert decodeZigzag(encodeZigzag(-1)) == -1
  assert decodeZigzag(encodeZigzag(-1234567)) == -1234567
  assert decodeZigzag(encodeZigzag(high(int64))) == high(int64)
  assert decodeZigzag(encodeZigzag(low(int64))) == low(int64)

  var buf: array[maxVarIntLen, byte] = default(array[maxVarIntLen, byte])
  assert writeVu64(buf, encodeZigzag(-1)) == 1
  var raw: uint64 = 0
  assert readVu64(buf, raw) == 1
  assert raw == 1'u64 and decodeZigzag(raw) == -1

  assert writeVu64(buf, encodeZigzag(-64)) == 1
  assert readVu64(buf, raw) == 1
  assert raw == 127'u64 and decodeZigzag(raw) == -64

  assert writeVu64(buf, encodeZigzag(-120)) == 1
  assert writeVu64(buf, encodeZigzag(-121)) == 2
