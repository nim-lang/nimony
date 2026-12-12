
import std / [syncio]

proc foo(x: typedesc[int]) = echo "int"

foo int



# a type class formal (`typedesc`, `A | B`) is a generic match, never an
# equal one: it is less specific than the formals it accepts
template k(x: typedesc): string = "bare"
template k(x: typedesc[int]): string = "int"
echo k(char), k(int)

template q(x: typedesc): string = "bare"
template q[T](x: typedesc[T]): string = "gen"
template r(x: typedesc; y: int): string = "bare"
template r[T](x: typedesc[T]; y: int|string): string = "gen"
template t(x: int): string = "int"
template t(x: int|string): string = "or"
template u(x: int|string): string = "or"
template u[T](x: T): string = "T"
echo q(int), r(int, 1), t(1), t("a"), u(1), u(1.0)
