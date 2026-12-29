# An iterator value outlives the loop that passes it a `var` argument. The loop
# that names the iterator does not make a value.
iterator it(b: var int): int {.closure.} =
  inc b
  yield b
proc drive(v: iterator (b: var int): int {.closure.}) = discard
var n = 1
for x in it(n): discard x
drive(it)
