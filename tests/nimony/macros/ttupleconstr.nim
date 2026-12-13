# A tuple constructor reaches a macro as `nnkTupleConstr`, as in Nim 2, and a
# macro-built `nnkTupleConstr` is an untyped tuple constructor.
import std / [syncio, macros]

macro kindStr(a: untyped): untyped =
  result = newStrLitNode($a.kind & " len=" & $a.len)

macro mkTup(a, b: untyped): untyped =
  result = newNimNode(nnkTupleConstr)
  result.add a
  result.add b

echo kindStr((1, 2))
echo kindStr(())
echo kindStr((a: 1, b: 2))
echo kindStr((1))
let t = mkTup(3, "x")
echo t[0], " ", t[1]
