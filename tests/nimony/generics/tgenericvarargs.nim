# issue #2731
import std/syncio
proc g[T](x: varargs[T]): int = x.len
proc h[T](x: varargs[T]): T = x[x.len-1]
echo g(1), " ", g(1, 2, 3), " ", g("a", "b"), " ", h("x", "yz"), " ", h(4.5)

proc s[T](x: varargs[seq[T]]): int = x.len
echo s(@[1], @[2])

# called from a generic routine
proc fromGeneric[T](x: T): int = g(x, x)
echo fromGeneric(1), " ", fromGeneric("a")
proc after[T](a: int; xs: varargs[T]; b: T): int = a + xs.len
proc afterGeneric[T](x: T): int = after(10, x, x, x) + after(100, x)
echo afterGeneric('c')
proc fixed(xs: varargs[int]): int = xs.len
proc fixedGeneric[T](x: T): int = fixed(1, 2) + fixed()
echo fixedGeneric("s")
proc callback[T](f: proc (xs: varargs[T]): int {.nimcall.}; x: T): int = f(x, x, x)
echo callback(fixed, 1)
proc copied[T](xs: varargs[T]): int =
  let ys: openArray[T] = xs
  let t = (ys, 1)
  t[0].len
echo copied(1, 2), " ", copied("a")
