# The last expression of a routine body is typed as the return type, like
# `result = x`: a tuple, array or set literal there gets its element types.
import std/syncio

func tup(): (float, int8) = (1, 4)
func arr(): array[2, float] = [1, 4]
func st(): set[uint8] = {1, 2}
func branches(c: bool): (float, int8) =
  if c: (1, 2) else: (3, 4)

echo tup()[0], " ", tup()[1], " ", arr()[1], " ", st().card, " ", branches(false)[0]

# an overloaded routine name there is picked by the return type (llms#647)
type Cb = proc (x: int): int {.nimcall.}
proc step(x: int): int = x + 1
proc step(x: string): string = x
proc exprBody(): Cb = step
proc stmtsTail(): Cb =
  discard 0
  step
proc branchTail(c: bool): Cb =
  if c: step else: step

# a name the return type does not pick stays a statement
template note(x: int) = discard
proc stmtTail(): int =
  template note(): untyped = echo "note"
  result = 1
  note

echo exprBody()(1), " ", stmtsTail()(2), " ", branchTail(true)(3)
echo stmtTail()
