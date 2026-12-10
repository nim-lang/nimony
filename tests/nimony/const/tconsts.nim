import std/assertions

func test =
  const myPair = (a: 10, b: 20)
  assert myPair[0] == 10
  assert myPair.b == 20

test()

# a const holding `low(int64)` crashed the compile-time evaluator (#2634)
const int64Extremes = [low(int64), -1'i64, 0'i64, high(int64)]
assert int64Extremes[0] == -9223372036854775807'i64 - 1
assert int64Extremes[3] == 9223372036854775807'i64
const lowInt64 = low(int64)
assert -(lowInt64 + 1) == high(int64)

# a subscript of a constant array or tuple folds (#137 of nimony-bugs-llms)
func mkArr(): array[2, int] = [1, 2]
const
  arr = [[1, 2], [3, 4]]
  called = mkArr()
  tup = (5, "six")
  offset: array[3..4, char] = ['a', 'b']
  sub = (arr[1][0], called[1], tup[1], offset[4])
assert sub == (3, 2, "six", 'b')

# a float converted to an integer type truncates toward zero
const truncated = (int(1.5), int64(-1.5), int8(-128.9), uint8(255.9), uint64(1e19))
assert truncated == (1, -1'i64, -128'i8, 255'u8, 10000000000000000000'u64)

# a conversion to `bool` is `true` for every value other than 0
const bools = (bool(256'i32), bool(-1), bool(0'u8), bool(1))
assert bools == (true, true, false, true)

# a field of a constant object folds
type Box = object
  v: int
func mkBox(v: int): Box = Box(v: v)
const box = Box(v: 3)
const fields = (box.v, mkBox(4).v)
assert fields == (3, 4)

# a float converted to an integer range truncates first, then is range-checked
const rangedTrunc = (Natural(3.7), range[1..2](2.9), Natural(-0.5), range[1'u8..9'u8](2.5))
assert rangedTrunc[0] == 3 and rangedTrunc[1] == 2 and rangedTrunc[2] == 0 and rangedTrunc[3] == 2'u8

# a conversion to a distinct type converts to the distinct's base type
type
  DistInt = distinct int
  DistNat = distinct Natural
const distTrunc = (DistInt(3.7), DistNat(3.7))
assert int(distTrunc[0]) == 3 and int(distTrunc[1]) == 3

# a conversion to a tuple type folds (nimony-bugs-llms#114)
type
  IntPair = (int, int)
  NamedPair = tuple[a, b: int]
const convPair = IntPair((1, 2))
const convNamed = NamedPair((3, 4))
assert convPair[1] == 2
assert convNamed.b == 4
