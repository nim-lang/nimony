# A call in the value of an assignment inside a loop body is a barrier like a
# call statement, so a fact about a global from before the loop does not
# survive the back-edge.

{.feature: "staticContracts".}
{.feature: "assumeSync".}

var g = 0
proc bump(): int =
  g = 100
  result = 1
func pure(): int = 1

proc forAsgn(s: array[6, int]): int =
  g = 0
  var y = 0
  result = 0
  for i in 0 ..< 3:
    result += s[g]
    y = bump()
  discard y

proc whileAsgn(s: array[6, int]): int =
  g = 0
  var y = 0
  var i = 0
  result = 0
  while i < 3:
    result += s[g]
    y = bump()
    inc i
  discard y

proc pureAsgn(s: array[6, int]): int =
  g = 0
  var y = 0
  result = 0
  for i in 0 ..< 3:
    result += s[g]          # fine: `pure` writes nothing
    y = pure()
  discard y

discard forAsgn([1, 2, 3, 4, 5, 6])
discard whileAsgn([1, 2, 3, 4, 5, 6])
discard pureAsgn([1, 2, 3, 4, 5, 6])
