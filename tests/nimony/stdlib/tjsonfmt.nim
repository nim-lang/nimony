import std/[assertions, json, jsonfmt, math, opt, random, strutils, syncio, tables]

type
  Color = enum
    colRed = "red"
    colBlue = "blue"

  SmallRange = range[1..5]

  Item = object
    id: int
    name: string
    score: float
    active: bool
    color: Color
    tags: seq[string]
    note: Opt[string]

  Tag = object
    code: string

func addJson(s: var Json; x: Tag) =
  s.addJson "TAG:" & x.code

proc stdJson[T](x: T): string =
  var t = toJson(x)
  result = $t

proc check(s, want: string) =
  assert s == want, "got: " & s & "\nwant: " & want
  var tree = parseJson(s)
  assert not tree.hasError, "invalid JSON: " & s & " (" & tree.errorMsg & ")"

proc check(j: Json; want: string) =
  check($j, want)

block objects_via_table_constructors:
  check %{"x": 1}, """{"x":1}"""
  check %{"x": 1, "y": 2}, """{"x":1,"y":2}"""
  check %{"content-type": "application/json", "type": "text"},
    """{"content-type":"application/json","type":"text"}"""
  check %{"key": @[1, 2, 3]}, """{"key":[1,2,3]}"""

  # Runtime keys escape automatically
  let k = "k\"1\n"
  check %{k: [1, 0, 42]}, """{"k\"1\n":[1,0,42]}"""

  # Heterogeneous objects via array of (string, Json)
  let s = "say \"hi\"\nline2\\end\b\f\r\t\x00\x0b\x1f"
  check %{"s": %s, "n": %42, "ok": %true, "c": %'\n',
          "mix": %(1, "two", {"k": 3.5}, JsonNull),
          "tag": %Tag(code: "X-9")},
    """{"s":"say \"hi\"\nline2\\end\b\f\r\t\u0000\u000b\u001f","n":42,"ok":true,"c":"\n","mix":[1,"two",{"k":3.5},null],"tag":"TAG:X-9"}"""

  # Dynamic / conditional fields via seq of pairs @{"k": %v}
  var obj = @{"text": %"hi"}
  obj.add ("note", %"extra")
  check %obj, """{"text":"hi","note":"extra"}"""

  let empty: seq[(string, Json)] = @[]
  check %empty, "{}"

block numbers_chars_and_strings:
  func pureBuild(n: Natural; r: SmallRange; i8: int8; i64: int64;
                 u8: uint8; u64: uint64; f32: float32): Json =
    %{"n": %n, "r": %r, "i8": %i8, "i64": %i64, "u8": %u8, "u64": %u64, "f32": %f32}

  check pureBuild(Natural(3), SmallRange(4), -8'i8, low(int64),
                  255'u8, high(uint64), 1.5'f32),
    """{"n":3,"r":4,"i8":-8,"i64":-9223372036854775808,"u8":255,"u64":18446744073709551615,"f32":1.5}"""

  check %{"nan": NaN, "inf": Inf, "ninf": -Inf},
    """{"nan":null,"inf":null,"ninf":null}"""
  check %{"nan32": float32(NaN), "inf32": float32(Inf)},
    """{"nan32":null,"inf32":null}"""

  check %'a', "\"a\""
  check %'"', "\"\\\"\""
  check %'\x00', "\"\\u0000\""
  check %"", "\"\""
  check %"Ελληνικά / 日本語", "\"Ελληνικά / 日本語\""

  let cs: cstring = "hi\"there"
  check %cs, """"hi\"there""""

block arrays_and_tuples:
  check %[1, 2, 3], "[1,2,3]"
  let emptyArr: seq[int] = @[]
  check %emptyArr, "[]"
  check %[%1, %"two", %true, %{"a": 3}], """[1,"two",true,{"a":3}]"""
  check %(1, "two", true, {"a": 3}), """[1,"two",true,{"a":3}]"""
  check %(42,), "[42]"

block dollars_and_strutils_interop:
  let myArr = @[1, 2, 3]
  let myInt = 42
  let myKey = "a\"b"
  check &("""{"key":""", %myArr, "}"), """{"key":[1,2,3]}"""
  check &("""{"key":[1,0,""", %myInt, "]}"), """{"key":[1,0,42]}"""
  check &("{", %myKey, ":[1]}"), """{"a\"b":[1]}"""

  # Binary `std/strutils.%` coexists cleanly with unary `jsonfmt.%`
  try:
    assert "$1=$2" % ["a", "b"] == "a=b"
  except ErrorCode:
    assert false

  # `template $` satisfies `Stringable`
  let xs = @[%1, %2]
  assert $xs == "@[1, 2]"

block composition_and_trees:
  proc payload(hasImg: bool; mime, data, prompt: string; note: Opt[string]): Json =
    let parts =
      if hasImg: %({"inline_data": {"mime_type": mime, "data": data}}, {"text": prompt})
      else: %[{"text": prompt}]
    var fields = @{"parts": parts}
    if note.isSome:
      fields.add ("note", %note.get(""))
    %fields

  check payload(true, "image/png", "AAAA", "hi\nthere", some("extra")),
    """{"parts":[{"inline_data":{"mime_type":"image/png","data":"AAAA"}},{"text":"hi\nthere"}],"note":"extra"}"""
  check payload(false, "", "", "hi", none[string]()),
    """{"parts":[{"text":"hi"}]}"""

  proc genTree(r: var Rand; depth: int): Json =
    if depth <= 0: return JsonNull
    %{"kids":
      if r.rand(1.0) > 0.5:
        [genTree(r, depth - 1), genTree(r, depth - 1), JsonNull, JsonNull]
      else:
        [genTree(r, depth - 1), JsonNull, JsonNull, JsonNull]}

  var rng = initRand(42'i64)
  let tree = genTree(rng, 4)
  var parsed = parseJson($tree)
  assert not parsed.hasError, $tree

block parity_with_std_json:
  let a = Item(id: 7, name: "widget \"alpha\"\nline2\\ok", score: 3.75, active: true,
    color: colBlue, tags: @["fast", "v2", "a\tb"], note: some("featured"))
  let b = Item(id: 8, name: "plain", score: 2.5, active: false,
    color: colRed, tags: @[], note: none[string]())

  assert $(%(a)) == stdJson(a)
  assert $(%(b)) == stdJson(b)
  assert $(%(@[a, b])) == stdJson(@[a, b])

  var buf = Json(newStringOfCap(256))
  buf.addJson a
  assert $buf == stdJson(a)
  # `buf` is already `Json`, so it embeds verbatim without double-escaping
  check %{"item": buf}, """{"item":""" & stdJson(a) & "}"

  var emptyBuf = Json("")
  emptyBuf.addJson [1, 2]
  check emptyBuf, "[1,2]"

  var tbl = initOrderedTable[string, int]()
  tbl["a\"b"] = 1
  tbl["c"] = 2
  assert $(%(tbl)) == stdJson(tbl)

  var emptyTbl = initTable[string, int]()
  check %emptyTbl, "{}"

block borrowed_ops_and_single_eval:
  let a = %{"x": 1}
  let b = %{"x": 1}
  assert a == b
  assert a.len == 7

  var calls = 0
  proc nextVal(c: var int): int =
    inc c
    c
  check %nextVal(calls), "1"
  assert calls == 1

echo "jsonfmt ok"
