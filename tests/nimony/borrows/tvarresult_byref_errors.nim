# The first parameter of a `var T` result is passed by reference unless it is
# a `sink` (#3187): it stays the callee's own, so nothing may be borrowed from
# it, not even through a callee that forwards its argument's storage: a `sink`
# parameter dies when the callee returns. (A view result is the view itself, so
# returning a view parameter is fine, see `types/tseq_of_openarray`.) A plain
# value (no `ptr`, `ref`, `seq`, `string` or view in it) cannot be borrowed
# from at all: such a signature is an error (#3482).

type
  O = object
    a: array[1, int]
  D = distinct array[1, int]

proc direct(a: array[1, int]): var int = a[0]
proc bySink(a: sink array[1, int]): var int = a[0]
proc sinkSeq(s: sink seq[int]): var int = s[0]
proc atField(o: O): var int = o.a[0]
proc atTuple(t: (array[1, int], int)): var int = t[0][0]
proc atDistinct(d: D): var int = array[1, int](d)[0]
proc directInt(i: int): var int = (addr i)[]
proc generic[T](x: T): var T = x

var vi = 1
generic(vi) = 10
