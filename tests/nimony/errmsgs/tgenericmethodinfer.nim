# A method whose generic parameter its receiver does not bind is reported
# with the names as written.

type
  Base[T] = ref object of RootObj
    x: T
method m[T, U](b: Base[T]) {.base.} = discard
var b = Base[int](x: 1)
m[int, int](b)
