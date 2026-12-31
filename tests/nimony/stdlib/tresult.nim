import std/[assertions, result]

proc parsePort(s: string): Result[int, string] =
  # bare ok/err — the missing type parameter is inferred from the return type
  if s == "": result = err("empty")
  else: result = ok(8080)

proc main {.raises.} =
  # Ok case
  let a = parsePort("80")
  assert a.isOk
  assert not a.isErr
  assert a.get(0) == 8080
  assert a.error("none") == "none"      # total accessor falls back on the wrong variant
  assert a.unsafeGet == 8080

  # Err case
  let b = parsePort("")
  assert b.isErr
  assert not b.isOk
  assert b.get(-1) == -1
  assert b.error("?") == "empty"

  # unsafeGet raises BugError on Err
  var raised = false
  try:
    discard b.unsafeGet
  except:
    raised = true
  assert raised

  # Result[T, T] doubles as an either / this-or-that
  let c = ok[int, int](5)
  let d = err[int, int](7)
  assert c.get(0) == 5
  assert d.error(0) == 7

func pure(s: string): int =
  # the accessors are funcs, so a func can call them
  let r = if s == "": err[int, string]("empty") else: ok[int, string](s.len)
  result = if r.isOk and not r.isErr: r.get(0) else: r.error("").len

assert pure("abc") == 3
assert pure("") == 5

# `?` yields the value or returns the error from the enclosing proc.
var evaluated = 0

proc half(n: int): Result[int, string] =
  {.cast(assumeSync).}: inc evaluated
  if n mod 2 == 0: result = ok(n div 2)
  else: result = err("odd")

proc quarter(n: int): Result[string, string] = # another value type
  let h = ?half(n)
  result = ok($(?half(h)))

proc sumHalves(xs: seq[int]): Result[int, string] =
  var sum = 0
  for x in xs: sum += ?half(x)
  discard ?half(sum)
  result = ok(sum)

assert quarter(12).get("") == "3"
assert evaluated == 2                    # the operand is evaluated once
assert quarter(6).error("") == "odd"
assert quarter(3).error("") == "odd"
assert evaluated == 5
assert sumHalves(@[2, 6]).get(0) == 4
assert sumHalves(@[2, 3, 4]).error("") == "odd"
assert sumHalves(@[2]).error("") == "odd"

proc take(r: var Result[string, string]): Result[int, string] =
  let s = ?r
  result = ok(s.len)

var full = ok[string, string]("value")
assert take(full).get(0) == 5
assert full.isOk and full.get("?") == "" # moved out of the operand

type Tracked = object
  id: int

var made, destroyed = 0

proc `=destroy`(t: Tracked) {.sideEffect.} =
  {.cast(assumeSync).}:
    if t.id != 0: inc destroyed
proc `=wasMoved`(t: var Tracked) = t.id = 0
proc `=copy`(dest: var Tracked; src: Tracked) {.error.}
proc `=dup`(src: Tracked): Tracked {.error.}

proc track(id: int): Result[Tracked, string] =
  if id < 0: result = err("negative")
  else:
    {.cast(assumeSync).}: inc made
    result = ok(Tracked(id: id))

proc total(a, b: Tracked): int = a.id + b.id

proc trackBoth(a, b: int): Result[int, string] =
  result = ok(total(?track(a), ?track(b)))

assert trackBoth(1, 2).get(0) == 3
assert made == 2 and destroyed == 2
# the second operand fails after the first value was moved out
assert trackBoth(3, -1).error("") == "negative"
assert made == 3 and destroyed == 3

try:
  main()
except:
  assert false, "unexpected exception"
