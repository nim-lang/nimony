import std/syncio
import deps / mvarargs_order

# the imported exact match wins in both orders of the local overloads
proc p(x: B; y: int64 = 1'i64) = echo "local"
proc p(xs: varargs[B]) = echo "varargs"

proc q(xs: varargs[B]) = echo "varargs"
proc q(x: B; y: int64 = 1'i64) = echo "local"

var d = D()
p(d)
q(d)
