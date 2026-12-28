# `p(1)`: no overload beats both others, in any order of the declarations.
proc p(x: int) = discard
proc p(x: int; rest: varargs[int]) = discard
proc p(xs: varargs[int]) = discard
p(1)

proc q(xs: varargs[int]) = discard
proc q(x: int; rest: varargs[int]) = discard
proc q(x: int) = discard
q(1)
