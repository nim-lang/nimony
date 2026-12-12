# issue #3422: a guard in an `and`/`or` chain in a value position is known
# while a later operand is checked
{.feature: "staticContracts".}
import std/syncio

func viaIf(a: seq[string]): bool =
  if 1 < a.len and a[0] == "run" and a[1] == "build": result = true
  else: result = false

func twoOperands(a: seq[string]): bool =
  result = 1 < a.len and a[1] == "build"

func threeOperands(a: seq[string]): bool =
  result = 1 < a.len and a[0] == "run" and a[1] == "build"

echo viaIf(@["run", "build"]), " ", twoOperands(@["run", "build"]), " ", threeOperands(@["run", "build"])

func pureLeft(a: openArray[int]; i: int): bool =
  result = 0 <= i and i < a.len and a[i] == 3

func orChain(a: seq[string]): bool =
  result = a.len < 2 or a[0] == "x" or a[1] == "y"

func notAnd(a: seq[string]): bool =
  result = not (a.len < 2 or a[0] == "x") and a[1] == "y"

proc sideEffects(a: seq[string]): bool =
  var calls = 0
  result = (inc calls; 1 < a.len) and (inc calls; a[0] == "run") and (inc calls; a[1] == "build")
  echo calls

echo pureLeft([1, 2, 3], 2), " ", pureLeft([1, 2, 3], 5), " ", pureLeft([1, 2, 3], -1)
echo orChain(@["a"]), " ", orChain(@["a", "y"]), " ", orChain(@["a", "b"])
echo notAnd(@["a", "y"]), " ", notAnd(@["x", "y"]), " ", notAnd(@["a"])
echo sideEffects(@["run", "build"]), " ", sideEffects(@["walk", "build"]), " ", sideEffects(@["run"])
