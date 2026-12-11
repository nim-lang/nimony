# `typeof(for …)` is the type of the expression the loop body ends in, as in
# Nim: what `collect` uses as the element type (#3234).
import std / [syncio, assertions]

let a = newSeq[typeof(for i in 1 .. 3: i * 2)]()
assert typeof(a) is seq[int]

# implicit `items` / `pairs`
let b = newSeq[typeof(for c in "ab": c)]()
assert typeof(b) is seq[char]
let c = newSeq[typeof(for i, x in [1.5, 2.5]: (i, x))]()
assert typeof(c) is seq[(int, float)]

# nested loops and a branch without `else`
let d = newSeq[typeof(for i in 1 .. 3:
  for s in ["x", "y"]:
    if i > 1: s & $i)]()
assert typeof(d) is seq[string]

# the loop is never run
proc boom(): int =
  quit "typeof ran its operand"
let e = newSeq[typeof(for i in 1 .. 3: boom())]()
assert e.len == 0
echo "typeof(for) ok"
