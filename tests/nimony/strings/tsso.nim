## Tests for SSO string correctness across short (<= 7), medium (8-14),
## and long (> 14) string sizes.

import std / [syncio, assertions, strutils, tables, hashes]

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

proc testEndStoreWithStart() =
  # Verify endStore(s, start) across short/medium/long tiers, boundary offsets,
  # shrunk heap buffers, COW copies, and clamped start values.
  proc assertConsistent(actual, expected: string) =
    assert actual.len == expected.len
    assert actual == expected
    assert cmp(actual, expected) == 0
    assert hash(actual) == hash(expected)
    if expected.len >= 4:
      assert actual.startsWith(expected[0 .. 3])
    if expected.len >= 8:
      assert actual.startsWith(expected[0 .. 7])
    for i in 0 ..< expected.len:
      assert actual[i] == expected[i]

  # 1. Incremental appends from empty through short -> medium -> long.
  var built = ""
  var refStr = ""
  let chunks = ["a", "bc", "def", "gh", "ijklm", "nopqrst", "uvwxyz0123456789"]
  for ch in chunks:
    let old = built.len
    let p = beginStore(built, old + ch.len, old)
    assert p != nil
    copyMem(p, readRawData(ch), ch.len)
    endStore(built, old)
    refStr.add(ch)
    assertConsistent(built, refStr)

  # 2. Overwriting at boundary offsets around AlwaysAvail (0, 2, 6, 7, 8, 15).
  var longS = makeHeap30()
  var longRef = makeHeap30()
  for start in [0, 2, 6, 7, 8, 15]:
    let tag = "XY"
    let p = beginStore(longS, longS.len, start)
    assert p != nil
    copyMem(p, readRawData(tag), 2)
    endStore(longS, start)
    longRef[start] = 'X'
    longRef[start + 1] = 'Y'
    assertConsistent(longS, longRef)

  # 3. Negative start clamps to 0 and still refreshes the prefix cache.
  var negLong = makeHeap30()
  let pn = beginStore(negLong, negLong.len, -5)
  assert pn != nil
  pn[0] = 'Z'
  pn[1] = 'Q'
  endStore(negLong, -5)
  var negRef = makeHeap30()
  negRef[0] = 'Z'
  negRef[1] = 'Q'
  assertConsistent(negLong, negRef)

  # 4. Shared COW long string: writes both inside and past the prefix cache.
  let shared = makeHeap30()
  var cowA = shared
  let pa = beginStore(cowA, cowA.len, 0)
  assert pa != nil
  pa[0] = '!'
  endStore(cowA, 0)
  assert shared[0] == '0'
  var expA = makeHeap30()
  expA[0] = '!'
  assertConsistent(cowA, expA)

  var cowB = shared
  let pb = beginStore(cowB, cowB.len, 10)
  assert pb != nil
  pb[0] = '@'
  endStore(cowB, 10)
  assert shared[10] == '0'
  var expB = makeHeap30()
  expB[10] = '@'
  assertConsistent(cowB, expB)

  # 5. Reused heap buffer shrunk below AlwaysAvail, then grown via beginStore.
  var shrunk = makeHeap30()
  shrunk.setLen(3) # "012" on heap
  let ps = beginStore(shrunk, 18, 3)
  assert ps != nil
  let tail = "ABCDEFGHIJKLMNO"
  copyMem(ps, readRawData(tail), tail.len)
  endStore(shrunk, 3)
  assertConsistent(shrunk, "012ABCDEFGHIJKLMNO")

  # 6. start > newLen clamps to newLen (0 writable bytes); prefix stays valid.
  var clamped = makeHeap30()
  let pc = beginStore(clamped, 5, 20)
  assert pc != nil
  endStore(clamped, 20)
  assertConsistent(clamped, "01234")

testBeginStoreSwarPad()
testNegativeLengths()
testEndStoreWithStart()

echo "all ok"
