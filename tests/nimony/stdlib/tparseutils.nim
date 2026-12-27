import std/[assertions, math, parseutils]

block: # parseHex
  var num: int = 0
  assert parseHex("", num) == 0
  assert num == 0
  assert parseHex("4E_69_ED", num) == 8
  assert num == 0x4E69ED
  assert parseHex("X", num) == 0
  assert num == 0x4E69ED
  assert parseHex("#ABC", num) == 4
  assert num == 0xABC
  assert parseHex("ABC", num, maxLen = 1) == 1
  assert num == 0xA
  assert parseHex("ABX", num, maxLen = 2) == 2
  assert num == 0xAB
  var num8: int8 = 0
  assert parseHex("0x_4E_69_ED", num8) == 11
  assert num8 == 0xED'i8
  assert parseHex("0x_4E_69_ED", num8, 3, 2) == 2
  assert num8 == 0x4E'i8
  var num8u: uint8 = 0
  assert parseHex("0x_4E_69_ED", num8u) == 11
  assert num8u == 237
  var num64: int64 = 0
  assert parseHex("4E69ED4E69ED", num64) == 12
  assert num64 == 86216859871725

  assert parseHex("x2x", num, start = 1) == 1
  assert num == 2
  assert parseHex("123def", num, start = 2, maxLen = 2) == 2
  assert num == 0x3d

block: # skipUntil
  assert skipUntil("Hello World", {'W', 'e'}) == 1
  assert skipUntil("Hello World", {'W'}) == 6
  assert skipUntil("Hello World", {'W', 'd'}) == 6
  assert skipUntil("Hello World", 'o') == 4
  assert skipUntil("Hello World", 'o', 4) == 0
  assert skipUntil("Hello World", 'W') == 6
  assert skipUntil("Hello World", 'w') == 11

block:
  var ret: int64 = 3'i64
  assert parseBiggestInt("0", ret) == 1
  assert ret == 0
  assert parseBiggestInt("1", ret) == 1
  assert ret == 1
  assert parseBiggestInt("-1", ret) == 2
  assert ret == -1
  assert parseBiggestInt("2", ret) == 1
  assert ret == 2
  assert parseBiggestInt("-2", ret) == 2
  assert ret == -2
  assert parseBiggestInt("10", ret) == 2
  assert ret == 10
  assert parseBiggestInt("-10", ret) == 3
  assert ret == -10
  assert parseBiggestInt("123", ret) == 3
  assert ret == 123
  assert parseBiggestInt("-123", ret) == 4
  assert ret == -123
  assert parseBiggestInt($high(int64), ret) == 19
  assert ret == high(int64)
  assert parseBiggestInt($low(int64), ret) == 20
  assert ret == low(int64)
  # out of range -> negative processed-char count, `ret` left unchanged
  ret = 7'i64
  assert parseBiggestInt("9223372036854775808", ret) == -19   # int64.high + 1
  assert ret == 7'i64
  assert parseBiggestInt("-9223372036854775809", ret) == -20  # int64.low - 1
  assert ret == 7'i64
  assert parseBiggestInt("99999999999999999999999", ret) == -23
  assert ret == 7'i64
  # no integer at all is still 0 (distinct from the overflow signal)
  assert parseBiggestInt("abc", ret) == 0
  assert ret == 7'i64

block:
  var ret: uint64 = 3'u64
  assert parseBiggestUInt("0", ret) == 1
  assert ret == 0'u64
  assert parseBiggestUInt("1", ret) == 1
  assert ret == 1'u64
  assert parseBiggestUInt("2", ret) == 1
  assert ret == 2'u64
  assert parseBiggestUInt("10", ret) == 2
  assert ret == 10'u64
  assert parseBiggestUInt("123", ret) == 3
  assert ret == 123'u64
  assert parseBiggestUInt($high(uint64), ret) == 20
  assert ret == high(uint64)
  # out of range -> negative processed-char count, `ret` left unchanged
  ret = 7'u64
  assert parseBiggestUInt("18446744073709551616", ret) == -20  # uint64.high + 1
  assert ret == 7'u64
  assert parseBiggestUInt("-5", ret) == -2                     # negative is out of range
  assert ret == 7'u64
  assert parseBiggestUInt("abc", ret) == 0
  assert ret == 7'u64

block:
  var ret: float64 = 3.0
  assert parseBiggestFloat("0", ret) == 1
  assert ret == 0.0
  assert parseBiggestFloat("0?", ret) == 1
  assert ret == 0.0
  assert parseBiggestFloat("1", ret) == 1
  assert ret == 1.0
  assert parseBiggestFloat("-1", ret) == 2
  assert ret == -1.0
  assert parseBiggestFloat("0.5", ret) == 3
  assert ret == 0.5
  assert parseBiggestFloat("-0.5", ret) == 4
  assert ret == -0.5
  assert parseBiggestFloat("0.25", ret) == 4
  assert ret == 0.25
  assert parseBiggestFloat("-0.25", ret) == 5
  assert ret == -0.25
  assert parseBiggestFloat("-0.25a", ret) == 5
  assert ret == -0.25
  assert parseBiggestFloat("1234567890123456", ret) == 16
  assert ret == 1234567890123456.0
  assert parseBiggestFloat("-1234567890123456", ret) == 17
  assert ret == -1234567890123456.0
  assert parseBiggestFloat("1.234567890123456", ret) == 17
  assert ret == 1.234567890123456
  assert parseBiggestFloat("-1.234567890123456", ret) == 18
  assert ret == -1.234567890123456
  assert parseBiggestFloat("1e0", ret) == 3
  assert ret == 1.0
  assert parseBiggestFloat("1e+0", ret) == 4
  assert ret == 1.0
  assert parseBiggestFloat("+1e+0", ret) == 5
  assert ret == 1.0
  assert parseBiggestFloat("-1e0", ret) == 4
  assert ret == -1.0
  assert parseBiggestFloat("-1e-0", ret) == 5
  assert ret == -1.0
  assert parseBiggestFloat("1e1", ret) == 3
  assert ret == 10
  assert parseBiggestFloat("+1e+1", ret) == 5
  assert ret == 10
  assert parseBiggestFloat("1e-1", ret) == 4
  assert ret == 0.1
  assert parseBiggestFloat("-1e-1", ret) == 5
  assert ret == -0.1
  assert parseBiggestFloat("+1e-1", ret) == 5
  assert ret == 0.1
  assert parseBiggestFloat("1e16", ret) == 4
  assert ret == 1e16
  assert parseBiggestFloat("+1e+16", ret) == 6
  assert ret == 1e16
  assert parseBiggestFloat("1e-16", ret) == 5
  assert ret == 1e-16
  assert parseBiggestFloat("1e300", ret) == 5
  assert ret == 1e300
  assert parseBiggestFloat("1e-300", ret) == 6
  assert ret == 1e-300
  assert parseBiggestFloat("2.3456789e300", ret) == 13
  assert ret == 2.3456789e300
  assert parseBiggestFloat("-2.3456789e-300", ret) == 15
  assert ret == -2.3456789e-300
  assert parseBiggestFloat("nan", ret) == 3
  assert ret.classify == fcNan
  assert parseBiggestFloat("NAN", ret) == 3
  assert ret.classify == fcNan
  assert parseBiggestFloat("inf", ret) == 3
  assert ret.classify == fcInf
  assert parseBiggestFloat("-inf", ret) == 4
  assert ret.classify == fcNegInf

block: # correctly rounded decimal -> float64, no `strtod`
  # The slow path is a big-decimal reader, so these must come out bit for bit
  # as the C library reads them: an exact halfway between two doubles goes
  # half-to-even, and digits past the 17th still decide the result.
  var ret: float64 = 3.0
  assert parseBiggestFloat("2.2250738585072011e-308", ret) == 23
  assert cast[int64](ret) == 0x000FFFFFFFFFFFFF'i64   # the largest subnormal
  assert parseBiggestFloat("2.2250738585072012e-308", ret) == 23
  assert cast[int64](ret) == 0x0010000000000000'i64   # rounds up to the smallest normal
  assert parseBiggestFloat("9007199254740993", ret) == 16        # 2^53 + 1
  assert cast[int64](ret) == 0x4340000000000000'i64
  assert parseBiggestFloat("9007199254740992.5", ret) == 18      # a tie, to even
  assert cast[int64](ret) == 0x4340000000000000'i64
  assert parseBiggestFloat("2.4703282292062327e-324", ret) == 23 # just under half of
  assert cast[int64](ret) == 0x0000000000000000'i64              # the smallest subnormal
  assert parseBiggestFloat("2.4703282292062328e-324", ret) == 23
  assert cast[int64](ret) == 0x0000000000000001'i64
  assert parseBiggestFloat("7.8459735791271921e65", ret) == 21
  assert cast[int64](ret) == 0x4D9DCD0089C1314E'i64
  assert parseBiggestFloat("123456789012345678901234567890", ret) == 30
  assert cast[int64](ret) == 0x45F8EE90FF6C373E'i64
  # The exact expansion of the double nearest 0.1, and one digit past it.
  assert parseBiggestFloat("0.1000000000000000055511151231257827021181583404541015625", ret) == 57
  assert cast[int64](ret) == 0x3FB999999999999A'i64
  assert parseBiggestFloat("0.10000000000000000555111512312578270211815834045410156251", ret) == 58
  assert cast[int64](ret) == 0x3FB999999999999A'i64
  assert parseBiggestFloat("1e-323", ret) == 6
  assert cast[int64](ret) == 0x0000000000000002'i64
  assert parseBiggestFloat("1.7976931348623158e308", ret) == 22  # still finite
  assert cast[int64](ret) == 0x7FEFFFFFFFFFFFFF'i64
  assert parseBiggestFloat("1e309", ret) == 5
  assert ret.classify == fcInf

block: # parseBin
  var num: int = 0
  assert parseBin("", num) == 0
  assert num == 0
  assert parseBin("0100_1110_0110_1001_1110_1101", num) == 29
  assert num == 5138925
  assert parseBin("3", num) == 0
  assert num == 5138925
  var num8: int8 = 0
  assert parseBin("0b_0100_1110_0110_1001_1110_1101", num8) == 32
  assert num8 == 0b1110_1101'i8
  assert parseBin("0b_0100_1110_0110_1001_1110_1101", num8, 3, 9) == 9
  assert num8 == 0b0100_1110'i8
  var num8u: uint8 = 0
  assert parseBin("0b_0100_1110_0110_1001_1110_1101", num8u) == 32
  assert num8u == 237
  var num64: int64 = 0
  assert parseBin("0100111001101001111011010100111001101001", num64) == 40
  assert num64 == 336784608873
  assert parseBin("xx0b101", num, start = 2) == 5
  assert num == 5

block: # parseOct
  var num: int = 0
  assert parseOct("", num) == 0
  assert num == 0
  assert parseOct("0o23464755", num) == 10
  assert num == 5138925
  assert parseOct("8", num) == 0
  assert num == 5138925
  var num8: int8 = 0
  assert parseOct("0o_1464_755", num8) == 11
  assert num8 == -19
  assert parseOct("0o_1464_755", num8, 3, 3) == 3
  assert num8 == 102
  var num8u: uint8 = 0
  assert parseOct("1464755", num8u) == 7
  assert num8u == 237
  var num64: int64 = 0
  assert parseOct("2346475523464755", num64) == 16
  assert num64 == 86216859871725
  assert parseOct("x77", num, start = 1) == 2
  assert num == 0o77

block: # parseIdent
  var ident = "old"
  assert parseIdent("", ident) == 0
  assert ident == "old"
  assert parseIdent("_foo1 bar", ident) == 5
  assert ident == "_foo1"
  assert parseIdent("1foo", ident) == 0
  assert ident == "_foo1"
  assert parseIdent("x abc", ident, start = 2) == 3
  assert ident == "abc"
  assert parseIdent("Hello World") == "Hello"
  assert parseIdent("Hello World", 1) == "ello"
  assert parseIdent("Hello World", 5) == ""
  assert parseIdent("Hello World", 6) == "World"

block: # parseChar
  var c = 'x'
  assert parseChar("", c) == 0
  assert c == 'x'
  assert parseChar("abc", c) == 1
  assert c == 'a'
  assert parseChar("abc", c, start = 2) == 1
  assert c == 'c'
  assert parseChar("abc", c, start = 3) == 0
  assert c == 'c'

block: # skipWhitespace and skip
  assert skipWhitespace(" \t\v\r\n\fx") == 6
  assert skipWhitespace("") == 0
  assert skipWhitespace("x \t", start = 1) == 2
  assert skip("abc", "ab") == 2
  assert skip("abc", "abc") == 3
  assert skip("abc", "abd") == 0
  assert skip("abc", "") == 0
  assert skip("abc", "bc", start = 1) == 2
  assert skip("abc", "ab", start = 1) == 0

block: # parseUntil
  var token = "old"
  assert parseUntil("Hello World", token, {'W', 'o', 'r'}) == 4
  assert token == "Hell"
  assert parseUntil("Hello World", token, {'W'}) == 6
  assert token == "Hello "
  assert parseUntil("Hello World", token, 'W') == 6
  assert token == "Hello "
  assert parseUntil("Hello World", token, 'o') == 4
  assert token == "Hell"
  assert parseUntil("Hello World", token, 'o', 2) == 2
  assert token == "ll"
  assert parseUntil("Hello World", token, "Wor") == 6
  assert token == "Hello "
  assert parseUntil("Hello World", token, "Wor", 2) == 4
  assert token == "llo "
  assert parseUntil("Hello World", token, "xyz") == 11
  assert token == "Hello World"
  assert parseUntil("Hello", token, "") == 5
  assert token == "Hello"

block: # parseInt
  var num: int = 0
  assert parseInt("123", num) == 3
  assert num == 123
  assert parseInt("-123", num) == 4
  assert num == -123
  assert parseInt("xx-42", num, start = 2) == 3
  assert num == -42
  assert parseInt("12x", num) == 2
  assert num == 12
  assert parseInt("x", num) == 0
  assert num == 12

block: # string float wrappers
  var f: float = 0.0
  assert parseFloat("xx1.5", f, start = 2) == 3
  assert f == 1.5
  assert parseFloat("2.25x", f) == 4
  assert f == 2.25
  var bf: float64 = 0.0
  assert parseBiggestFloat("xx3.5", bf, start = 2) == 3
  assert bf == 3.5
  assert parseBiggestFloat("4.75x", bf) == 4
  assert bf == 4.75

block: # string wrappers and skipIgnoreCase
  assert skipIgnoreCase("CAPlow", "cap") == 3
  assert skipIgnoreCase("xxCAP", "cap", start = 2) == 3
  assert skipIgnoreCase("CAPlow", "cow") == 0
  var i64 = 0'i64
  assert parseBiggestInt("xx-42", i64, start = 2) == 3
  assert i64 == -42
  var u64 = 0'u64
  assert parseBiggestUInt("xx42", u64, start = 2) == 2
  assert u64 == 42'u64

block: # skipWhile and parseWhile
  assert skipWhile("aaab", {'a'}) == 3
  assert skipWhile("aaab", {'a'}, 2) == 1
  assert skipWhile("aaab", {'b'}) == 0
  var token = "old"
  assert parseWhile("aaab", token, {'a'}) == 3
  assert token == "aaa"
  assert parseWhile("xaaab", token, {'a'}, start = 1) == 3
  assert token == "aaa"
  assert parseWhile("aaab", token, {'b'}) == 0
  assert token == ""

block: # captureBetween
  assert captureBetween("Hello World", 'e') == "llo World"
  assert captureBetween("Hello World", 'e', 'r') == "llo Wo"
  assert captureBetween("xxHello", 'H', start = 2) == "ello"
  assert captureBetween("xxHello", 'H', 'l', start = 2) == "e"
  assert captureBetween("Hello", 'z') == ""
  assert captureBetween("", 'x') == ""

block: # parseSaturatedNatural
  var value = -1
  assert parseSaturatedNatural("848", value) == 3
  assert value == 848
  value = -1
  assert parseSaturatedNatural("+1_000_000", value) == 10
  assert value == 1_000_000
  value = -1
  assert parseSaturatedNatural("9223372036854775808", value) == 19
  assert value == high(int)
  value = -1
  assert parseSaturatedNatural("18446744073709551616", value) == 20
  assert value == high(int)
  value = -1
  assert parseSaturatedNatural("abc", value) == 0
  assert value == -1
  value = -1
  assert parseSaturatedNatural("xx12", value, start = 2) == 2
  assert value == 12

block: # parseUInt
  var value = uint(7)
  assert parseUInt("3450", value) == 4
  assert value == 3450'u
  assert parseUInt("xx3450", value, start = 2) == 4
  assert value == 3450'u
  assert parseUInt($high(uint), value) == len($high(uint))
  assert value == high(uint)
  value = uint(7)
  assert parseUInt("18446744073709551616", value) == -20
  assert value == 7'u
  assert parseUInt("-5", value) == -2
  assert value == 7'u
  assert parseUInt("abc", value) == 0
  assert value == 7'u

block: # parseSize
  var size = 0'i64
  assert parseSize("1  b", size) == 4
  assert size == 1
  assert parseSize("1k", size) == 2
  assert size == 1000
  assert parseSize("1 kib", size) == 5
  assert size == 1024
  assert parseSize("1.23GiB", size) == 7
  assert size == 1320702444
  assert parseSize("0.001k", size) == 6
  assert size == 1
  assert parseSize("0.0004k", size) == 7
  assert size == 0
  assert parseSize("0.0006k", size) == 7
  assert size == 1
  assert parseSize("1  ", size) == 1
  assert size == 1
  assert parseSize("1  B/s", size) == 4
  assert size == 1
  assert parseSize("1 kX", size) == 3
  assert size == 1000
  assert parseSize("1j", size) == 1
  assert size == 1
  assert parseSize("1 jib", size) == 2
  assert size == 1
  assert parseSize("1G/h", size, true) == 2
  assert size == 1073741824
  size = 42
  assert parseSize("-1b", size) == 0
  assert size == 42
  assert parseSize("abc", size) == 0
  assert size == 42
  assert parseSize(" 12", size) == 0
  assert size == 42
  assert parseSize("9223372036854775807", size) == 19
  assert size == int64.high

block: # interpolatedFragments
  var frags: seq[tuple[kind: InterpolatedKind, value: string]] = @[]
  try:
    for k, v in interpolatedFragments("  $this is ${an{  example}}  $$"):
      frags.add((k, v))
  except ErrorCode as e:
    assert e == ValueError
  assert frags.len == 6
  assert frags[0].kind == ikStr and frags[0].value == "  "
  assert frags[1].kind == ikVar and frags[1].value == "this"
  assert frags[2].kind == ikStr and frags[2].value == " is "
  assert frags[3].kind == ikExpr and frags[3].value == "an{  example}"
  assert frags[4].kind == ikStr and frags[4].value == "  "
  assert frags[5].kind == ikDollar and frags[5].value == "$"

  var raised = false
  try:
    for k, v in interpolatedFragments("$"):
      discard
  except ErrorCode as e:
    raised = e == ValueError
  assert raised

  raised = false
  try:
    for k, v in interpolatedFragments("${unclosed"):
      discard
  except ErrorCode as e:
    raised = e == ValueError
  assert raised

block: # parseInt and parseUInt reject what does not fit in an `int`
  var i = 7
  var u = 7'u
  assert parseInt($high(int), i) == len($high(int))
  assert i == high(int)
  assert parseInt($low(int), i) == len($low(int))
  assert i == low(int)
  assert parseUInt($high(uint), u) == len($high(uint))
  assert u == high(uint)
  i = 7
  u = 7'u
  when sizeof(int) == 4:
    assert parseInt("2147483648", i) == -10
    assert parseInt("-2147483649", i) == -11
    assert parseInt("4294967298 x", i) == -10     # 2 if it were truncated
    assert parseUInt("4294967296", u) == -10
  assert parseInt("9223372036854775808", i) == -19
  assert parseUInt("18446744073709551616", u) == -20
  assert i == 7
  assert u == 7'u

block: # integers: signs, `_`, leading zeros and the ends of the range
  var i = 7'i64
  var u = 7'u64
  for s in ["", "+", "-", "+-1", "-+1", "--1", "_1", "-_1", " 1", "x1", "/", ":"]:
    assert parseBiggestInt(s, i) == 0
    assert parseBiggestUInt(s, u) == 0
  assert i == 7'i64
  assert u == 7'u64
  assert parseBiggestInt("+42", i) == 3
  assert i == 42
  assert parseBiggestInt("1__0_ x", i) == 5       # any `_`s after a digit
  assert i == 10
  assert parseBiggestInt("12/", i) == 2           # the characters next to
  assert parseBiggestInt("12:", i) == 2           # `0` and `9`
  assert i == 12
  # 9 digits fit 32 bits and 19 fit 64 bits whatever they are; one more may not
  for s in ["999999999", "4294967295", "4294967296", "9999999999",
            "999999999999999999", "9223372036854775807"]:
    assert parseBiggestInt(s, i) == s.len
    assert $i == s
    assert parseBiggestInt("-" & s, i) == s.len + 1
    assert $i == "-" & s
    assert parseBiggestInt("000000000000000000000" & s, i) == s.len + 21
    assert $i == s
  for s in ["9999999999999999999", "10000000000000000000", "18446744073709551615"]:
    assert parseBiggestUInt(s, u) == s.len
    assert $u == s
    assert parseBiggestUInt("0_" & s & "_", u) == s.len + 3
    assert $u == s
  assert parseBiggestInt("-9_223_372_036_854_775_808", i) == 26
  assert i == low(int64)
  i = 7
  u = 7
  assert parseBiggestInt("9_223_372_036_854_775_808 x", i) == -25
  assert parseBiggestInt("-9223372036854775809", i) == -20
  for s in ["18446744073709551616", "18446744073709551619", "18446744073709551620",
            "99999999999999999999", "100000000000000000000", "36893488147419103232"]:
    assert parseBiggestInt(s, i) == -s.len
    assert parseBiggestUInt(s, u) == -s.len
  assert parseBiggestUInt("-0", u) == -2          # a `-` is out of range, even for 0
  assert i == 7'i64
  assert u == 7'u64

block: # parseHex: every character
  const Digits = "0123456789abcdef"
  for c in 0 .. 255:
    var n = 7
    var expected = 0
    var found = false
    for k in 0 .. 15:
      if Digits[k] == chr(c) or (k >= 10 and chr(c) == chr(ord('A') + k - 10)):
        expected = k
        found = true
    let len = parseHex($chr(c), n)
    if found:
      assert len == 1
      assert n == expected
    else:
      assert len == 0                             # `_` and `#` alone are no number
      assert n == 7
