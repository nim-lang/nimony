# nimony#2726: a `static` parameter cannot hold a `set`; the compiler would
# have to decide that `{A, B}` and `{B, A}` are the same value.
type
  E = enum
    A
    B
  R[M: static set[E]] = object
  S[M: static[(int, set[E])]] = object
  T[M: static array[2, set[E]]] = object
  Fine[N: static int] = object

proc f(x: R[{A, B}]) = discard
f(R[{B, A}]())

proc g(x: static set[E]) = discard

var ok: Fine[3]
