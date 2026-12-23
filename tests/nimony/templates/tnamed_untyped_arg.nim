# A named argument for an `untyped` parameter passes the argument, not `a = 1`.
import std/syncio

template t(a: untyped): untyped = a + 10
template d(a, b: untyped): untyped = a - b

echo t(a = 1)
echo d(b = 2, a = 10)
