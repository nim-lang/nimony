import std/[assertions, sequtils, syncio]

func main =
  # ascending exclusive: [a, b)
  assert toSeq(3 ..< 7) == @[3, 4, 5, 6]
  assert toSeq(7 ..< 3) == @[]
  assert toSeq(5 ..< 5) == @[]

  # ascending inclusive: [a, b]
  assert toSeq(3 .. 7) == @[3, 4, 5, 6, 7]
  assert toSeq(7 .. 3) == @[]
  assert toSeq(5 .. 5) == @[5]

  # descending inclusive at both ends: [b, a] traversed downward
  assert toSeq(7 >.. 3) == @[7, 6, 5, 4, 3]
  assert toSeq(3 >.. 7) == @[]
  assert toSeq(5 >.. 5) == @[5]

  # stepped variants
  assert toSeq(countdown(9, 2, 3)) == @[9, 6, 3]
  assert toSeq(countup(2, 9, 3)) == @[2, 5, 8]

  # `>..` matches `countdown` for step 1
  assert toSeq(7 >.. 3) == toSeq(countdown(7, 3))

  # unsigned descending inclusive must stop at zero
  assert toSeq(3'u >.. 0'u) == @[3'u, 2'u, 1'u, 0'u]

  # over a `range` type, with and without a step (nimony-bugs-llms#160)
  type R = range[0..9]
  var s: seq[int] = @[]
  for i in countdown(R(9), R(0), 2): s.add i
  for i in countup(R(0), R(8), 2): s.add i
  for i in countdown(R(2), R(0)): s.add i
  for i in countup(R(7), R(9)): s.add i
  assert s == @[9, 7, 5, 3, 1, 0, 2, 4, 6, 8, 2, 1, 0, 7, 8, 9]

  # `countdown` with a step over `char`, an enum or `uint8`, and over a
  # `range` without 1 and no step
  type
    E = enum ea, eb, ec, ed, ee
    R5 = range[5..9]
  var cs = ""
  for c in countdown('k', 'a', 3): cs.add c
  assert cs == "kheb"
  assert toSeq(countdown(ee, ea, 2)) == @[ee, ec, ea]
  assert toSeq(countdown(10'u8, 0'u8, 3)) == @[10'u8, 7'u8, 4'u8, 1'u8]
  s = @[]
  for i in countdown(R5(9), R5(5)): s.add i
  assert s == @[9, 8, 7, 6, 5]

  # a `uint64` range across 2^63 (#3694)
  const mid = 0x8000_0000_0000_0000'u64
  assert toSeq(countdown(mid + 1'u64, mid - 2'u64)) ==
    @[mid + 1'u64, mid, mid - 1'u64, mid - 2'u64]
  assert toSeq(countdown(high(uint64), high(uint64) - 5'u64, 3)) ==
    @[high(uint64), high(uint64) - 3'u64]
  when sizeof(int) == 8:
    assert toSeq(countdown(high(uint64), 5'u64, high(int))) == @[high(uint64), mid]
  # `int64` values that differ only in the upper 32 bits
  assert toSeq(countdown(0x1_0000_0001'i64, 0xFFFF_FFFF'i64)) ==
    @[0x1_0000_0001'i64, 0x1_0000_0000'i64, 0xFFFF_FFFF'i64]
  assert toSeq(countdown(1'i64, -0x1_0000_0000'i64, high(int32).int)).len == 3
  # steps with `b + step > high(T)`
  assert toSeq(countdown(high(int), high(int) - 1, 5)) == @[high(int)]
  assert toSeq(countdown(high(int), low(int), high(int))) ==
    @[high(int), 0, -high(int)]
  assert toSeq(countdown(127'i8, -128'i8, 100)) == @[127'i8, 27'i8, -73'i8]

  # `items` of an enum whose `high` fills its storage: no step past `high`
  # (nimony-bugs-llms#122)
  type
    E1 = enum e253 = 253, e254, e255
    E2 = enum f40000 = 40000, f40001
    E4 = enum g0 = 2147483646, g1 = 2147483647
  var n = 0
  for v in E1: inc n
  for v in E2: inc n
  for v in E4: inc n
  assert n == 7

main()
