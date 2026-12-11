import std/[assertions, syncio]

type
  Color = enum
    red, green, blue

  Custom = object
    value: int

func `$`(x: Custom): string =
  "custom"

let nums = @[1, 2, 3]
let emptyNums: seq[int] = @[]
let names = @["a", "b"]
let charSeq = @['a', 'b']
let customSeq = @[Custom(value: 1)]
let arr = [4, 5]
var emptyArr: array[0, int]
let chars = {'a', 'b'}
var emptyChars: set[char]
let colors = {red, green, blue}
let sl = 1 .. 3
let strSl = "a" .. "c"
let mixedSl = 1 .. "c"
let named = (x: 1, y: "two")
let unnamed = (1, "two")
let single = (42,)

func showOpen(x: openArray[int]): string =
  $x

let cs: cstring = "abc"
let nilCs: nil cstring = nil
assert $'a' == "a"
assert $cs == "abc"
assert $nilCs == ""
assert $true == "true"
assert $false == "false"
assert $"abc" == "abc"
assert $green == "green"
assert $1'i8 == "1"
assert $1'i16 == "1"
assert $1'i32 == "1"
assert $1'i64 == "1"
assert $1'u8 == "1"
assert $1'u16 == "1"
assert $1'u32 == "1"
assert $1'u64 == "1"
assert $1.5 == "1.5"
assert $1.5'f32 == "1.5"
assert $(-1'i8) == "-1"
assert $high(uint64) == "18446744073709551615"
assert $low(int64) == "-9223372036854775808"

assert $nums == "@[1, 2, 3]"
assert $emptyNums == "@[]"
assert $names == "@[\"a\", \"b\"]"
assert $charSeq == "@['a', 'b']"
assert $customSeq == "@[custom]"
assert $arr == "[4, 5]"
assert $emptyArr == "[]"
assert $chars == "{'a', 'b'}"
assert $emptyChars == "{}"
assert $colors == "{red, green, blue}"
assert $sl == "1 .. 3"
assert $strSl == "a .. c"
assert $mixedSl == "1 .. c"
assert $named == "(x: 1, y: \"two\")"
assert $unnamed == "(1, \"two\")"
assert $single == "(42,)"
assert $Custom(value: 1) == "custom"
assert showOpen([6, 7]) == "[6, 7]"
assert $(@[@[1], @[2]]) == "@[@[1], @[2]]"

echo $nums
echo $emptyNums
echo $names
echo $charSeq
echo $customSeq
echo $arr
echo $emptyArr
echo $chars
echo $emptyChars
echo $colors
echo $sl
echo $strSl
echo $mixedSl
echo $named
echo $unnamed
echo $single
echo $Custom(value: 1)
echo showOpen([6, 7])
echo $(@[@[1], @[2]])
let qc: cstring = "q\t"
echo $(@[qc])
