# issue #3790: a `case` expression with a branch that binds a pattern and ends
# in a `noreturn` call.
import std/syncio

type R = object
  case
  of Good: g: int
  of Bad: b: int

proc localInCall(r: R): int =
  result = case r
    of Good(g): g
    of Bad(b):
      let code = b
      quit($code)

proc nestedIf(r: R): int =
  let n = case r
    of Good(g): g
    of Bad(b):
      if b > 0:
        echo "positive"
      quit(1)
  result = n

proc leadingBranch(r: R): int =
  result = case r
    of Bad(b):
      let code = b
      quit($code)
    of Good(g): g

proc second(b: int): int =
  echo "second"
  result = b

proc order(r: R): int =
  let n = case r
    of Good(g): g
    of Bad(b):
      echo "first"
      quit(second(b))
  result = n

echo localInCall(R.Good(g: 1)), " ", nestedIf(R.Good(g: 2)), " ",
  leadingBranch(R.Good(g: 3)), " ", order(R.Good(g: 4))
echo order(R.Bad(b: 3))
