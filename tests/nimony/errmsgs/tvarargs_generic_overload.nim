proc show[T](x: T) = discard
proc show[T](xs: varargs[T]) = discard

show(1)
show(1, 2)

proc put[T](xs: varargs[T]) = discard
proc put[T](x: T; rest: varargs[T]) = discard

put(1)
put("a", "b")
