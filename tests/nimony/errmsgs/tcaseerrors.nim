let a = "abc"

case a
of "abc", "def": discard
of "ghi", "jkl", a: discard
of "mno", "abc": discard

let b = 123

case b
of 123, 456: discard
of 789, 122..124, b: discard
of 456: discard
else: discard

let c = cstring"abc"

case c
of cstring"abc", cstring"def": discard
of cstring"ghi", cstring"jkl", c: discard
of cstring"mno", cstring"abc": discard

case b
of 123: discard
of 456:
  foo()
else: discard

proc gi[T: int](x: T) =
  case x
  of 1: discard
  else: discard

proc gs[T: string](x: T) =
  case x
  of "abc": discard
  else: discard

template wide(x: untyped): untyped = int64(x)

let e = 46'i32
case e
of wide(1), wide(2): discard
else: discard
