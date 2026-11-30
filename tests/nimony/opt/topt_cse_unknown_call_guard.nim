# The same for a guard fact: after `fp(q)` the `.requires` on `q[]` is not
# proven any more and must be checked again.

proc wr(p: ptr int) = p[] = 0

proc mk(): ptr int {.noinline.} =
  result = cast[ptr int](alloc0(sizeof(int)))
  result[] = 5

proc get(p: ptr int): int {.requires: (p[] > 0), inline.} = p[]

proc guarded(fp: proc (p: ptr int) {.nimcall.}): int {.noinline.} =
  let q = mk()
  let a = get(q)
  fp(q)
  result = a + get(q)    # the contract fails: `q[]` is 0 now

discard guarded(wr)
