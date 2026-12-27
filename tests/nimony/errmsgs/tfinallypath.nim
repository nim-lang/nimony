# A `finally` may write a path that only the `try` names.
type R = object
  n, m: int

proc whole(): R {.ensures: result.n == 1.} =
  try:
    return R(n: 1)
  finally:
    result = R(n: 2)

proc field(): R {.ensures: result.n == 1.} =
  try:
    return R(n: 1)
  finally:
    result.n = 2

proc nested(): R {.ensures: result.n == 1.} =
  try:
    try:
      return R(n: 1)
    finally:
      discard
  finally:
    result = R(n: 2)

proc afterBreak(r: var R) =
  block b:
    try:
      r.n = 0
      break b
    finally:
      r = R(n: 100)
  {.assert: r.n == 0.}
