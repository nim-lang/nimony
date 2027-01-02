import std/syncio

type Foo[T] = object

proc foo[T](x: T) = echo "broad"
proc foo[T](x: Foo[T]) = echo "specific Foo[T]"

# test linearmatch:
proc fooPtr[T](x: T) = echo "broad ptr"
proc fooPtr[T](x: ptr T) = echo "ptr"
proc fooPtr[T](x: ptr Foo[T]) = echo "specific ptr Foo[T]"

proc bar[T](x: Foo[T]) =
  foo(123)
  foo(x)
  var i = 456
  fooPtr(i)
  fooPtr(addr i)
  fooPtr(addr x)

bar(Foo[int]())

# `echo` and `twice` check their arguments again. A call that names an instance
# by then is resolved: neither the generic nor another overload competes.
type Src = object
  n: int

proc make[T: HasDefault](s: Src): T = default(T)
proc make(s: Src): string = "plain"
proc sized[T: HasDefault](s: Src): T = default(T)
proc pick[T](s: Src; x: T): string = "generic"
proc pick(s: Src; x: int): string = "int"
template twice(x: int): int = x + x

let src = Src(n: 1)
echo make[int](src), " ", make(src)
echo pick[int](src, 1), " ", pick(src, 1), " ", pick(src, "a")
let doubled: int = twice(sized[int](src))
echo doubled
