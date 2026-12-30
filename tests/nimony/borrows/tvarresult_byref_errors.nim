# The first parameter of a `var T` result is passed by reference unless it is
# a `sink` (#3187): it stays the callee's own, so nothing may be borrowed from
# it, not even through a callee that forwards its argument's storage: a `sink`
# parameter dies when the callee returns. (A view result is the view itself, so
# returning a view parameter is fine, see `types/tseq_of_openarray`.) A plain
# first parameter is an error of its own, see `mut/tvarresult_plain_param`.
# An `openArray` is read-only, so a `var T` cannot be derived from it either.

proc bySink(a: sink array[1, int]): var int = a[0]
proc sinkSeq(s: sink seq[int]): var int = s[0]

func firstC(x: openArray[char]): var char = x[0]
func atString(s: string): var char = firstC(s)

# `.establishesBorrow` allows the signature only: the body and the calls are
# checked as usual
proc atFirst(a: array[1, int]): var int {.establishesBorrow.} = a[0]
proc ofLocal(a: array[1, int]): var int {.establishesBorrow.} =
  var local = [1]
  result = atFirst(local)

let fixed = [1]
atFirst(fixed) = 2
