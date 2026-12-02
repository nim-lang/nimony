{.feature: "implicitGenerics".}
import std/syncio

# A type class as a parameter type declares a generic parameter: each implicit
# routine behaves as the explicit one next to it.
type Lenable = concept
  proc len(x: Self): int

proc ex1[T: SomeInteger](a, b: T): int = sizeof(a) + sizeof(b)
proc im1(a, b: SomeInteger): int = sizeof(a) + sizeof(b)
proc ex2[T, U: int or float](a: T; b: U): int = sizeof(a) + sizeof(b)
proc im2(a, b: int or float): int = sizeof(a) + sizeof(b)
proc ex3[T: Lenable](x: T): int = x.len
proc im3(x: Lenable): int = x.len
proc ex4[T; U: SomeInteger](x: T; y: U): int = sizeof(y)
proc im4[T](x: T; y: SomeInteger): int = sizeof(y)
func im5(x: SomeInteger): int = int(x) + 1
iterator im6(x: SomeInteger): int =
  yield int(x)
proc ex7[T: SomeInteger](x: var T; y: T) = x = y
proc im7(x: var SomeInteger; y: SomeInteger) = x = y
proc outer(): int =
  proc inner(x: SomeInteger): int = int(x)
  result = inner(1'u8) + inner(2'i64)

echo ex1(1'i8, 2'i8), " ", im1(1'i8, 2'i8)
echo ex2(1, 2.0), " ", im2(1, 2.0)
echo ex3("abc"), " ", im3("abc"), " ", im3(@[1, 2])
echo ex4("a", 3'u16), " ", im4("a", 3'u16)
echo im5(2'u8), " ", outer()
for v in im6(5'i16): echo v
var x7 = 1'i16
var y7 = 1'i16
ex7(x7, 5'i16)
im7(y7, 5'i16)
echo x7, " ", y7
