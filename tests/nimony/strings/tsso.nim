## Tests for SSO string correctness across short (<= 7), medium (8-14),
## and long (> 14) string sizes.

import std / [syncio, assertions, strutils, tables]

# ---- len ----

func testLen() =
  var s = ""
  assert s.len == 0
  s = "hello"
  assert s.len == 5
  s = "abcdefg"       # exactly AlwaysAvail (7)
  assert s.len == 7
  s = "abcdefgh"      # medium (8)
  assert s.len == 8
  s = "abcdefghijklmn" # medium max (14)
  assert s.len == 14
  s = "abcdefghijklmno" # long (15)
  assert s.len == 15
  s = "this is a long string here" # long (26)
  assert s.len == 26

testLen()
echo "len ok"

# ---- add char ----

func testAddChar() =
  var s = ""
  s.add 'a'
  s.add 'b'
  s.add 'c'
  assert s.len == 3
  assert s[0] == 'a'
  assert s[2] == 'c'
  # grow to medium (> 7 chars, <= 14)
  s.add 'd'
  s.add 'e'
  s.add 'f'
  s.add 'g'
  s.add 'h'
  assert s.len == 8
  assert s[7] == 'h'
  # grow to long (> 14 chars)
  s.add 'i'
  s.add 'j'
  s.add 'k'
  s.add 'l'
  s.add 'm'
  s.add 'n'
  s.add 'o'
  assert s.len == 15
  assert s[14] == 'o'

testAddChar()
echo "add char ok"

# ---- add str ----

func testAddStr() =
  var s = "hello"
  s.add " world"
  assert s.len == 11
  assert s[0] == 'h'
  assert s[10] == 'd'

testAddStr()
echo "add str ok"

# ---- equality ----

func testEq() =
  # short strings
  assert "hello" == "hello"
  assert not ("hello" == "world")
  # long strings
  assert "this is a long string here" == "this is a long string here"
  assert not ("this is a long string here" == "this is a long string there")

testEq()
echo "equality ok"

# ---- concatenation ----

func testConcat() =
  # short result
  var c = "foo" & "bar"
  assert c.len == 6
  assert c[0] == 'f'
  assert c[5] == 'r'
  # long result (> 14)
  var z = "abcdefghij" & "klmnopqrstu"
  assert z.len == 21
  assert z[20] == 'u'

testConcat()
echo "concat ok"

# ---- startsWith ----

func testStartsWith() =
  # empty prefix always matches
  assert "hello".startsWith("")
  assert "".startsWith("")

  # short prefix in longer string
  assert "hello".startsWith("hel")

  # exact short match
  assert "hel".startsWith("hel")

  # short prefix, first char mismatch
  assert not "hello".startsWith("world")

  # s shorter than prefix
  assert not "he".startsWith("hel")

  # medium prefix (8 chars)
  assert "abcdefghij".startsWith("abcdefgh")
  assert not "abcdefghij".startsWith("xbcdefgh")
  assert not "abcdefghij".startsWith("abcdefgx")

  # long s, short prefix (inline cache covers it)
  assert "this is a long string".startsWith("thi")
  assert "this is a long string".startsWith("this is")   # exactly 7 chars

  # long s, medium prefix
  assert "this is a long string".startsWith("this is a")
  assert not "this is a long string".startsWith("this is b")

  # long s, long prefix
  assert "this is a long string".startsWith("this is a long")
  assert not "this is a long string".startsWith("this is a long X")

  # a short prefix still in the heap tier: its `bytes` cache is valid only up
  # to its length, and the bytes above it are stale, not zero
  var shrunk = "ada@example.com"   # heap (15 chars)
  shrunk.setLen(0)
  shrunk.add "name"                # heap, len 4, cache "name" + stale "exa"
  assert "name.0".startsWith(shrunk)
  assert "name".startsWith(shrunk)
  assert not "nam".startsWith(shrunk)
  assert not "nbme.0".startsWith(shrunk)
  var reserved = newStringOfCap(32) # heap from the start, cache never written
  reserved.add "na"
  assert "name".startsWith(reserved)
  assert not "nb".startsWith(reserved)
  # ... and as `s`: the stale bytes must not make a longer prefix match
  assert not shrunk.startsWith("nameexa")
  assert shrunk.startsWith("nam")

testStartsWith()
echo "startsWith ok"

# ---- beginStore SWAR pad & negative resize lengths ----

proc makeInline7(): string =
  result = ""
  result.add "abcdefg"

proc makeMedium12(): string =
  result = ""
  result.add "abcdefghijkl"

proc makeHeap30(): string =
  result = ""
  result.add "0123456789012345"
  result.add "67890123456789"

proc testBeginStoreSwarPad() =
  var tab = initTable[string, int]()
  tab["xyz"] = 42
  tab["abZ"] = 77
  tab["aQR"] = 99

  # 7-byte short inline -> 3 bytes (start = 0)
  var s7 = makeInline7()
  let p7 = beginStore(s7, 3, 0)
  assert p7 != nil
  p7[0] = 'x'
  p7[1] = 'y'
  p7[2] = 'z'
  endStore(s7)
  assert s7.len == 3
  assert s7 == "xyz"
  assert tab.hasKey(s7)
  assert tab.getOrDefault(s7, -1) == 42
  s7.add('!')
  assert s7 == "xyz!"

  # 7-byte short inline -> 3 bytes (start > 0)
  var s7p = makeInline7()
  let p7p = beginStore(s7p, 3, 2)
  assert p7p != nil
  p7p[0] = 'Z'
  endStore(s7p)
  assert s7p.len == 3
  assert s7p == "abZ"
  assert tab.hasKey(s7p)
  assert tab.getOrDefault(s7p, -1) == 77
  s7p.add('!')
  assert s7p == "abZ!"

  # 12-byte medium inline -> 3 bytes (start = 0)
  var s12 = makeMedium12()
  let p12 = beginStore(s12, 3, 0)
  assert p12 != nil
  p12[0] = 'x'
  p12[1] = 'y'
  p12[2] = 'z'
  endStore(s12)
  assert s12.len == 3
  assert s12 == "xyz"
  assert tab.hasKey(s12)
  assert tab.getOrDefault(s12, -1) == 42
  s12.add('!')
  assert s12 == "xyz!"

  # 12-byte medium inline -> 3 bytes (start > 0)
  var s12p = makeMedium12()
  let p12p = beginStore(s12p, 3, 1)
  assert p12p != nil
  p12p[0] = 'Q'
  p12p[1] = 'R'
  endStore(s12p)
  assert s12p.len == 3
  assert s12p == "aQR"
  assert tab.hasKey(s12p)
  assert tab.getOrDefault(s12p, -1) == 99
  s12p.add('!')
  assert s12p == "aQR!"

proc checkNegOps(seed: string) =
  var a = seed
  a.setLen(-1)
  assert a.len == 0
  assert a == ""
  a.add('!')
  assert a == "!"

  var b = seed
  b.shrink(-1)
  assert b.len == 0
  assert b == ""
  b.add('!')
  assert b == "!"

  var c = seed
  let p = beginStore(c, -1, -3)
  assert p != nil
  endStore(c)
  assert c.len == 0
  assert c == ""
  c.add('!')
  assert c == "!"

proc testNegativeLengths() =
  checkNegOps("")
  checkNegOps(makeInline7())
  checkNegOps(makeMedium12())
  checkNegOps(makeHeap30())
  checkNegOps("012345678901234567890123456789")

  # Negative start with positive newLen clamps to 0.
  var s = makeInline7()
  let p = beginStore(s, 3, -5)
  assert p != nil
  p[0] = 'k'
  p[1] = 'e'
  p[2] = 'y'
  endStore(s)
  assert s == "key"

testBeginStoreSwarPad()
testNegativeLengths()

echo "all ok"
