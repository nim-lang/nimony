import mgenericexc

proc fail*(k: int) {.raises: E1[int].} =
  if k == 1: raise E2[int](v: 5)
  else: raise E1[int](v: 6)
