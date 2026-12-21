import std/assertions

# Folding integer formatting through a tuple preserves both 64-bit limits.
const extremes = block:
  let pair = (lo: low(int64), hi: high(uint64))
  $pair.lo & " " & $pair.hi
assert extremes == "-9223372036854775808 18446744073709551615"

# An ordinary call still needs the original block, with its local binding.
func label(x: int): string =
  if x == 7: "seven" else: "other"
const viaCall = block:
  let pair = (first: 7, second: 8)
  label(pair.first)
assert viaCall == "seven"
