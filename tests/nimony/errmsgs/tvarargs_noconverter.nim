# Converters do not apply to the arguments of a `varargs` slot.

type MyInt = distinct int
converter toMy(x: int): MyInt = MyInt(x)

proc mys(xs: varargs[MyInt]) = discard
proc total(xs: varargs[int]) = discard
proc count[T](xs: varargs[T]) = discard

mys(1, 2)
total(@[1, 2, 3])
count(@[1, 2, 3])

# A converter takes one value, so one with a `varargs` parameter does not apply.
type Total = object
converter toTotal(xs: varargs[int]): Total = Total()
proc show(x: Total) = discard
show(3)
