# An override of a method with a `varargs[T]` parameter of another module.
import std/syncio
import deps/mvarargs_base

type
  B = ref object of A

method plain(a: B; xs: varargs[int]) = echo "B.plain ", xs.len
method middle(a: B; xs: varargs[string]; k: int) = echo "B.middle ", xs.len, " ", k

let a: A = B()
a.plain(1, 2)
a.plain()
a.middle("x", "y", 3)
