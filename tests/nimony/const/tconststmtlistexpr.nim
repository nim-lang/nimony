# Constants whose initializer is a `block`, `if`, `case` or `try` expression keep
# their values.

import std/syncio

const a = block: (let d = 3; d + 1)
const b: int = block:
  var s = 0
  for i in 1..4: s += i
  s
const e = block: (block: 7)
const f = if e == 1: "one" elif e == 7: "seven" else: "other"
const h: int8 = case f
  of "one": 1
  else: 64

proc p =
  const g = block: (let x = 2; x * 21)
  echo g

const t = (try: 1 except ErrorCode: 2)

echo a, " ", b, " ", e, " ", f, " ", h, " ", t
p()

# Such an expression as an element of an array, tuple or set constructor is
# evaluated with the element's type, not the type of the whole constant.
type O = object
  t: (int, int)
const arr = [(block: 2), 3]
const tup = (x: (block: "y"), z: [(block: 4'i8), 5])
const st = {(block: 1'u8)..3'u8, 7'u8}
const obj = O(t: ((block: 5), 6))
echo arr[0], " ", arr[1], " ", tup.x, " ", tup.z[0], " ", card(st), " ", obj.t[0]

# An enum value: the sub-compile declares the enum of a field it uses, and an
# array key evaluated to an enum field counts as its ordinal.
type E = enum ea, eb
const eBlock = (block: eb)
func mkE(): E = ea
let byKey = [mkE(): "x", eb: "y"]
echo eBlock, " ", byKey[eb]

# A constant `block` where no expected type reaches the evaluator: a `when`
# condition, an array length and a range bound (#639, #620).
when (block: 2 + 2 == 4): echo "four"
var blockLen: array[(block: 2), int]
type BlockR = range[(block: 1)..3]
var blockR: BlockR = 2
echo blockLen.len, " ", blockR
