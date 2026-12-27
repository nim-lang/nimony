# A `finally` that leaves a path alone keeps what the `try` says about it.
type R = object
  n, m: int

proc other(x: var int): R {.ensures: result.n == 1.} =
  try:
    return R(n: 1)
  finally:
    x = 2

proc sibling(): R {.ensures: result.n == 1.} =
  try:
    return R(n: 1)
  finally:
    result.m = 2

proc afterBreak(r: var R) =
  block b:
    try:
      r.n = 0
      break b
    finally:
      r.m = 100
  {.assert: r.n == 0.}

var x = 0
var r = other(x)
r = sibling()
afterBreak r
