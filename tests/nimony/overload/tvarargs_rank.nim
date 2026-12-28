import std/syncio

proc p(x: int) = echo "int"
proc p(xs: varargs[int]) = echo "varargs ", xs.len

p(1)
p(1, 2)
p()
echo compiles(p(1))

type Bag = object
  s: seq[int]

proc add(b: var Bag; x: int) = b.s.add x
proc add(b: var Bag; xs: varargs[int]) =
  for x in xs: b.add x

var b = Bag(s: @[])
b.add 1
b.add 2, 3
echo b.s.len

template t(x: string) = echo "string"
template t(xs: varargs[string, `$`]) = echo "strings"

t("a")
t("a", 1)

proc show[T](x: T) = echo "one"
proc show[T](xs: varargs[T]) = echo "many ", xs.len

show(1)
show(1, 2)
show([1, 2])
