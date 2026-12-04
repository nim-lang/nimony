# The last expression of a routine body is typed as the return type, like
# `result = x`: a tuple, array or set literal there gets its element types.
import std/syncio

func tup(): (float, int8) = (1, 4)
func arr(): array[2, float] = [1, 4]
func st(): set[uint8] = {1, 2}
func branches(c: bool): (float, int8) =
  if c: (1, 2) else: (3, 4)

echo tup()[0], " ", tup()[1], " ", arr()[1], " ", st().card, " ", branches(false)[0]
