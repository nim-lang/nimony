when defined(nimony):
  {.feature: "untyped".}   # so the `check` template's `xx != b` resolves to bool

import std/[json, streams, syncio, tables, opt]
import mjson_private

type Color = enum red, green, blue
type Holey = enum h1 = 1, h5 = 5, h10 = 10
type Blank = enum blankA = "", blankB = "b"
type Point = object
  x, y: int
  label: string
  shade: Color
type Box = object
  v: int
type Gen[T] = object
  a: T
type Boxed = object
  box: Box
type Tabled = object
  t: Table[string, int]
  ot: OrderedTable[string, int]
type Guide = object             # from Nim's tests/stdlib/tjsonutils.nim
  question: string
  answer: int
type Count = distinct int
type Numbers = object
  i8: int8
  i16: int16
  i32: int32
  i64: int64
  u: uint
  u8: uint8
  u16: uint16
  u32: uint32
  u64: uint64
  f32: float32
  f64: float64
  nat: Natural
  r: range[1..5]
  us: seq[uint64]
  o: Opt[int32]

proc fromJson(c: var JsonNode; typ: typedesc[Count];
              opts: var JsonOptions): Count {.raises.} =
  ## A reader that raises without recording a reason.
  if kind(c) == JString: raise ValueError
  result = Count(fromJson(c, int, opts))

template check(a, b) =
  let xx = a
  if xx != b:
    echo "test failed ", astToStr(a), ": got ", xx, " expected ", b
    quit 1

proc failure[T](src: string; tt: typedesc[T]; opts = JsonOptions()): string =
  ## `fromJson`'s error message; "no error" when it did not raise.
  var t = parseJson(src)
  try:
    discard fromJson(t, T, opts)
    result = "no error"
  except ErrorCode:
    result = errorMsg(t)

proc main() {.raises.} =
  block atoms:
    var t = parseJson("""{"a":1,"b":"hi","c":true,"d":null,"e":3.5}""")
    check len(t.root), 5
    check getInt(t{"a"}), 1
    check getStr(t{"b"}), "hi"
    check getBool(t{"c"}), true
    check kind(t{"d"}), JNull
    check getFloat(t{"e"}), 3.5

  block immutable_views:
    let t = parseJson("""{"a":1,"b":[2,3]}""")
    check $t, """{"a":1,"b":[2,3]}"""
    check kind(t.root), JObject
    check getInt(t{"a"}), 1
    check kind(t{"nope"}), JNull
    check hasError(t), false
    check errorMsg(t), ""
    let bad = parseJson("""{"a":}""")
    check hasError(bad), true
    check errorMsg(bad).len > 0, true

  block nested:
    var t = parseJson("""{"x":[1,2,{"y":42}]}""")
    var c = t{"x"}
    check kind(c), JArray
    check len(c), 3
    var elems: seq[int64] = @[]
    for el in items(c):
      var m = el
      if kind(m) == JInt: elems.add getInt(m)
    check elems.len, 2
    check elems[0], 1'i64
    check elems[1], 2'i64

  block round_trip:
    var t1 = parseJson("""{"a":[1,2,3],"b":"hi","c":{"x":1.5}}""")
    let s = $t1
    var t2 = parseJson(s)
    check $t2, s

  block control_chars_escaped:
    var t = parseJson("\"\\u0000\\u0001\\b\\u000b\\u001b\\u001f \"")
    check $t, "\"\\u0000\\u0001\\b\\u000b\\u001b\\u001f \""

  block exported_escaping:
    check escapeJson(""), "\"\""
    check escapeJson("plain"), "\"plain\""
    check escapeJson("a\"b\\c\L\t\x01"), "\"a\\\"b\\\\c\\n\\t\\u0001\""
    # from Nim's tests/stdlib/tjson.nim
    check escapeJsonUnquoted("\10Foo🎃barÄ"), "\\nFoo🎃barÄ"
    check escapeJsonUnquoted("\0\7\20"), "\\u0000\\u0007\\u0014"
    check escapeJson("\10Foo🎃barÄ"), "\"\\nFoo🎃barÄ\""
    check escapeJson("\0\7\20"), "\"\\u0000\\u0007\\u0014\""
    var buf = "p:"
    escapeJsonUnquoted("a\rb", buf)
    buf.add ","
    escapeJson("x\f\"", buf)
    check buf, "p:a\\rb,\"x\\f\\\"\""
    var back = parseJson(escapeJson("a\"b\\c\L\t\x01"))
    check $back, "\"a\\\"b\\\\c\\n\\t\\u0001\""

  block line_info:
    var t = parseJson("{\n  \"a\": 1\n}", "doc.json", KeepLineInfo)
    let c = t{"a"}
    check info(c).line, 2'i32
    check fileName(c), "doc.json"

  block typed_round_trip:
    let p = Point(x: 3, y: 4, label: "hi", shade: green)
    var tree = toJson(p)
    check $tree, """{"x":3,"y":4,"label":"hi","shade":"green"}"""
    var back = fromJson(tree, Point)
    check back.x, 3
    check back.label, "hi"
    check back.shade, green
    var shuffled = parseJson("""{"shade":"red","label":"lo","y":2,"x":1}""")
    let q = fromJson(shuffled, Point)    # members match fields by key, not position
    check q.x, 1
    check q.y, 2
    check q.label, "lo"
    check q.shade, red
    var priv = toJson(initSecret(5, "s"))  # private fields of another module
    check $priv, """{"id":5,"hidden":"s"}"""
    var privIn = parseJson("""{"hidden":"t","id":6}""")
    let sec = fromJson(privIn, Secret)
    check sec.id, 6
    check sec.hidden, "t"
    var holey = parseJson("[\"h5\",\"h10\"]")
    let hs = fromJson(holey, seq[Holey])
    check hs[0], h5
    check hs[1], h10
    var blank = parseJson("\"\"")
    check fromJson(blank, Blank), blankA

  block typed_errors:
    check failure("""[{"v":1},{"v":true}]""", seq[Box]), "expected int, found JBool"
    check failure("""{"x":1,"y":2,"label":"","shade":"pink"}""", Point), "unknown enum value: pink"
    check failure("\"h2\"", Holey), "unknown enum value: h2"
    check failure("\"\"", Holey), "unknown enum value: "   # not a hole
    check failure("""{"v":[]}""", seq[Box]), "expected array, found JObject"
    check failure("""{"answer":42}""", Guide), "missing member: question"
    check failure("""{"question":"q","answer":42,"author":"D"}""", Guide), "extra member"
    check failure("""{"box":{"v":"1"}}""", Boxed), "expected int, found JString"
    var short = parseJson("""{"answer":42}""")
    try: discard fromJson(short, Guide)
    except ErrorCode: discard
    check hasError(short), true
    discard fromJson(short, Guide, JsonOptions(allowMissingKeys: true))
    check errorMsg(short), ""            # a read that succeeds clears it

  block typed_allow_keys:       # ported from tjsonutils.nim's testJoptions
    let extra = """{"question":"6*9=?","answer":42,"author":"Douglas Adams"}"""
    var t = parseJson(extra)
    let g = fromJson(t, Guide, JsonOptions(allowExtraKeys: true))
    check g.question, "6*9=?"
    check g.answer, 42
    check failure(extra, Guide, JsonOptions(allowMissingKeys: true)), "extra member"
    var short = parseJson("""{"answer":42}""")
    let h = fromJson(short, Guide, JsonOptions(allowMissingKeys: true))
    check h.question, ""
    check h.answer, 42
    check failure("""{"answer":42}""", Guide, JsonOptions(allowExtraKeys: true)),
          "missing member: question"
    var both = parseJson("""{"answer":42,"author":"Douglas Adams"}""")
    let k = fromJson(both, Guide, JsonOptions(allowExtraKeys: true, allowMissingKeys: true))
    check k.question, ""
    check k.answer, 42

  block typed_with_discriminator:
    var tree = toJson(Box(v: 7), JsonOptions(typeFieldName: "type"))
    check $tree, """{"type":"Box","v":7}"""
    var gen = toJson(Gen[int](a: 1), JsonOptions(typeFieldName: "type"))
    check $gen, """{"type":"Gen","a":1}"""   # without its generic arguments
    # `fromJson` skips the discriminator (nimony-bugs-llms#247)
    let typed = JsonOptions(typeFieldName: "type")
    var nested = toJson(Boxed(box: Box(v: 5)), typed)
    check fromJson(nested, Boxed, typed).box.v, 5
    var untagged = parseJson("""{"v":3}""")
    check fromJson(untagged, Box, typed).v, 3

  block table_hooks:            # ported from jsonutils' Table hooks
    var src = parseJson("""{"t":{"two":2,"one":1},"ot":{"one":1,"three":3}}""")
    let foo = fromJson(src, Tabled)
    check foo.t == [("one", 1), ("two", 2)].toTable, true
    check foo.ot == [("one", 1), ("three", 3)].toOrderedTable, true
    var tree = toJson(Tabled(t: [("two", 2)].toTable, ot: [("one", 1), ("three", 3)].toOrderedTable))
    check $tree, """{"t":{"two":2},"ot":{"one":1,"three":3}}"""

  block option_hooks:           # ported from tjsonutils.nim's testOption
    var a = toJson(some("test"))
    check $a, "\"test\""
    check fromJson(a, Opt[string]).get(""), "test"
    var b = toJson(none[string]())
    check $b, "null"
    check fromJson(b, Opt[string]).isNone, true
    var c = toJson(some(42))
    check $c, "42"
    check fromJson(c, Opt[int]).get(0), 42
    var d = toJson(none[int]())
    check $d, "null"
    check fromJson(d, Opt[int]).isNone, true

  block raw_numbers:
    var small = parseJson("[1,2]", rawIntegers = true)
    var spellings: seq[string] = @[]
    for el in items(small.root):
      check kind(el), JString
      spellings.add getStr(el)
    check spellings.len, 2
    check spellings[0], "1"
    check spellings[1], "2"
    check $small, "[1,2]"

    var big = parseJson("18446744073709551615", rawIntegers = true)
    check kind(big.root), JString
    check getStr(big.root), "18446744073709551615"
    check $big, "18446744073709551615"

    var fl = parseJson("1.2300", rawFloats = true)
    check kind(fl.root), JString
    check getStr(fl.root), "1.2300"
    check $fl, "1.2300"

    var nested = parseJson("""{"a":[1.20,3],"b":true}""",
                           rawIntegers = true, rawFloats = true)
    check $nested, """{"a":[1.20,3],"b":true}"""

    var normal = parseJson("18446744073709551615")
    check kind(normal.root), JInt
    check $normal, "18446744073709551615"

    var line = parseJson("18446744073709551615", "raw.json", KeepLineInfo,
                         nil, rawIntegers = true)
    check fileName(line.root), "raw.json"
    check $line, "18446744073709551615"

    var s = newStringStream("[1.50]")
    var streamTree = parseJson(s, rawFloats = true)
    check $streamTree, "[1.50]"

  block error_as_null:
    # A malformed value becomes (null "msg"): still a JNull, still prints null,
    # but the diagnostic is recoverable.
    var t = parseJson("xyz")
    check kind(t.root), JNull       # reads as null to anything not looking
    check $t, "null"
    check isError(t.root), true     # ... but the error is recoverable
    check hasError(t), true
    check getStr(t.root), ""        # scalar readers degrade to defaults

  block clean_null_is_not_error:
    var t = parseJson("null")
    check kind(t.root), JNull
    check isError(t.root), false
    check hasError(t), false
    check errorMsg(t), ""

  block error_inside_array:
    var t = parseJson("[1, nul, 3]")
    check kind(t.root), JArray
    check len(t.root), 3
    check $t, "[1,null,3]"          # truncation-free print, errors look like null
    check hasError(t), true         # ... yet detectable
    var c = t.root
    var seen = 0
    for el in items(c):
      if isError(el): inc seen
    check seen, 1

  block out_of_range_int:
    # An integer literal beyond int64 (e.g. C's UINT64_MAX in header dumps) used
    # to abort the whole parse. One that fits uint64 stays an exact integer; a
    # larger one falls back to a float atom, JSON-style. The surrounding
    # integers still parse.
    var t = parseJson("[1, 18446744073709551615, 3, 18446744073709551616]")
    check kind(t.root), JArray
    check len(t.root), 4
    var c = t.root
    var ints: seq[int64] = @[]
    var floats = 0
    for el in items(c):
      var m = el
      if kind(m) == JInt: ints.add getInt(m)
      elif kind(m) == JFloat: inc floats
    check ints.len, 3
    check ints[0], 1'i64
    check ints[1], 0'i64          # beyond int64: `getInt` gives the default
    check ints[2], 3'i64
    check floats, 1
    check $t, "[1,18446744073709551615,3,1.8446744073709552e+19]"

  block error_inside_object:
    var t = parseJson("""{"a": 1, "b": nope}""")
    check kind(t.root), JObject
    check hasError(t), true
    check isError(t{"b"}), true
    check isError(t{"a"}), false

  block truncated_object:
    var t = parseJson("""{"a": 1""")  # missing closing brace
    check kind(t.root), JObject
    check hasError(t), true

  block malformed_is_never_silent:
    # Input that is not JSON must never parse as a clean (shorter) document.
    for bad in ["""{"a": 1 "b": 2}""", "[1 2]", """[{"a": 1 "b": 2}, 3]""",
                "[1] [2]", "{} x", "1 2", """{"a" 1}""", """{"a": 1, 2: 3}""",
                "[1, 2"]:
      var t = parseJson(bad)
      if not hasError(t): echo "accepted silently: ", bad
    for good in ["{}", "[]", """{"a": [1, {"b": null}], "c": "d"}""", " 1 "]:
      var t = parseJson(good)
      if hasError(t): echo "rejected: ", good, " ", errorMsg(t)

  block missing_key:
    # `{}` on an absent key (or a non-object root) used to hand back a nil
    # cursor that crashed the first reader; now it is a real `null`.
    var t = parseJson("""{"a": 1}""")
    check kind(t{"nope"}), JNull
    check getInt(t{"nope"}, 7), 7'i64
    check isError(t{"nope"}), false
    check len(t{"nope"}), 0
    var arr = parseJson("[1, 2]")
    check kind(arr{"a"}), JNull

  block nesting_limit:
    # Deeply nested input used to overflow the parser's stack.
    var deep = ""
    for i in 0..<100_000: deep.add '['
    var t = parseJson(deep)
    check kind(t.root), JArray
    check hasError(t), true
    var ok = ""
    for i in 0..<JsonMaxDepth: ok.add '['
    for i in 0..<JsonMaxDepth: ok.add ']'
    var t2 = parseJson(ok)
    check hasError(t2), false

  block unreadable_file:
    # `parseFile` on a file it cannot open used to `quit`.
    var t = parseFile("tjson_no_such_file.json")
    check kind(t.root), JNull
    check errorMsg(t), "tjson_no_such_file.json Error: cannot open file"

  block unreadable_input:
    # On POSIX a directory opens but cannot be read: that is reported, not a
    # syntax error. Windows refuses to open a directory as a file.
    var t = parseFile(".")
    check kind(t.root), JNull
    when defined(windows):
      check errorMsg(t), ". Error: cannot open file"
    else:
      check errorMsg(t), ". Error: cannot read from file"

  block numbers_round_trip:
    let n = Numbers(i8: low(int8), i16: high(int16), i32: low(int32),
                    i64: low(int64), u: 7, u8: high(uint8), u16: high(uint16),
                    u32: high(uint32), u64: high(uint64), f32: 0.25, f64: 1.5,
                    nat: 9, r: 3, us: @[0'u64, 9223372036854775808'u64],
                    o: some(-5'i32))
    var t = toJson(n)
    let s = $t
    check s, """{"i8":-128,"i16":32767,"i32":-2147483648,"i64":-9223372036854775808,""" &
             """"u":7,"u8":255,"u16":65535,"u32":4294967295,"u64":18446744073709551615,""" &
             """"f32":0.25,"f64":1.5,"nat":9,"r":3,"us":[0,9223372036854775808],"o":-5}"""
    var back = parseJson(s)
    let m = fromJson(back, Numbers)
    check m.i8, n.i8
    check m.i16, n.i16
    check m.i32, n.i32
    check m.i64, n.i64
    check m.u, n.u
    check m.u8, n.u8
    check m.u16, n.u16
    check m.u32, n.u32
    check m.u64, n.u64
    check m.f32, n.f32
    check m.f64, n.f64
    check m.nat, n.nat
    check m.r, n.r
    check m.us[0], n.us[0]
    check m.us[1], n.us[1]
    check m.o.get(0), -5'i32

    # Direct tree round-trip (UIntLit -> unsigned/signed/float & getInt/getFloat)
    let direct = fromJson(t, Numbers)
    check direct.u64, n.u64
    check direct.i8, n.i8
    var uSmall = toJson(5'u8)
    check getInt(uSmall.root), 5'i64
    check getFloat(uSmall.root), 5.0
    check fromJson(uSmall, int8), 5'i8
    check fromJson(uSmall, float32), 5.0'f32
    var uZero = toJson(0'u8)
    var uZeroErr = ""
    try: discard fromJson(uZero, range[1..5])
    except ErrorCode: uZeroErr = errorMsg(uZero)
    check uZeroErr, "out of range for 1..5"
    var uMax = parseJson("18446744073709551615")
    check fromJson(uMax, float) > 1.8e19, true

    # Boundary values: low(int64) - 1 -> JFloat, high(int64), 2^63
    var belowMin = parseJson("-9223372036854775809")
    check kind(belowMin.root), JFloat
    var maxSigned = parseJson("9223372036854775807")
    check fromJson(maxSigned, int64), high(int64)
    var pow2_63 = parseJson("9223372036854775808")
    check fromJson(pow2_63, uint64), 9223372036854775808'u64

    # Negative-only and unsigned subranges
    type NegRange = range[-10 .. -1]
    var negOk = parseJson("-5")
    check fromJson(negOk, NegRange), NegRange(-5)
    var uRangeOk = parseJson("3")
    check fromJson(uRangeOk, range[1'u8..5'u8]), range[1'u8..5'u8](3)

  block numbers_out_of_range:
    # Values outside the target type raise instead of wrapping around.
    type NegRange = range[-10 .. -1]
    check failure("200", int8), "out of range for int8"
    check failure("-1", uint8), "out of range for uint8"
    check failure("-1", uint64), "out of range for uint64"
    check failure("9223372036854775808", int64), "out of range for int"
    check failure("18446744073709551615", int64), "out of range for int"
    check failure("9", range[1..5]), "out of range for 1..5"
    check failure("0", NegRange), "out of range for -10..-1"
    check failure("-11", NegRange), "out of range for -10..-1"
    check failure("18446744073709551615", NegRange), "out of range for -10..-1"
    var uZeroNeg = toJson(0'u)
    var uZeroNegErr = ""
    try: discard fromJson(uZeroNeg, NegRange)
    except ErrorCode: uZeroNegErr = errorMsg(uZeroNeg)
    check uZeroNegErr, "out of range for -10..-1"
    check failure("0", range[1'u8..5'u8]), "out of range for 1..5"
    check failure("6", range[1'u8..5'u8]), "out of range for 1..5"
    check failure("-1", Natural), "out of range for 0.." & $high(int)
    check failure("1.5", int), "expected int, found JFloat"
    check failure("\"x\"", float32), "expected number, found JString"

  block non_finite_floats:
    # JSON has no NaN or infinity: `$` writes `null`, as `JSON.stringify` does,
    # so `parseJson($toJson(x))` always produces valid JSON.
    for x in [NaN, Inf, NegInf]:
      var t = toJson(x)
      check $t, "null"
      var back = parseJson($t)
      check hasError(back), false
      check kind(back.root), JNull
      check fromJson(back, Opt[float]).isNone, true
    var nan32 = toJson(float32(NaN))
    check $nan32, "null"
    let y = fromJson(nan32, float32)
    check y != y, true
    check failure("null", float32), "expected number, found JNull"

  block reader_without_reason:
    # A user reader that raises without a reason still leaves one on the tree.
    var t = parseJson("\"many\"")
    var raised = false
    try: discard fromJson(t, Count)
    except ErrorCode: raised = true
    check raised, true
    check hasError(t), true
    check errorMsg(t), "ValueError"

  echo "json self-tests passed"

try: main()
except ErrorCode as e: echo "unexpected ", e
