# A write to a field of a call's result is lost when the call returns a
# temporary, so it is rejected whatever the call's argument is (#3161).

type
  Counter = object
    n: int
  Box = object
    c: Counter
  CounterRef = ref Counter

proc get(b: Box): Counter = b.c   # returns a copy, not `var Counter`
proc make(): Counter = Counter(n: 1)
proc bump(x: var int) = inc x

# these write into a real location and stay accepted
proc getVar(b: var Box): var Counter = b.c
proc makeRef(): CounterRef = CounterRef(n: 1)
func pair(x: var int): tuple[x: var int] =
  result = (x: x)

proc main() =
  var b = Box(c: Counter(n: 1))
  b.get.n = 5
  inc b.get.n
  bump b.get.n
  make().n = 7

  b.getVar.n = 5
  inc b.getVar.n
  bump b.getVar.n
  makeRef().n = 7
  var i = 0
  pair(i).x = 3
  # an operator's result is a value too (planetis-m/nimony-bugs-llms#719)
  (1 + 1) = 3
  (i == 0) = true

main()

# The root of a statement list expression `(stmts; x)` is the root of `x`:
# statements before a temporary do not make it a location, and statements
# before a location keep it one.
proc stmtLists() =
  var b = Box(c: Counter(n: 1))
  (discard 0; get(b)).n = 1
  bump (discard 0; get(b)).n
  (discard 0; getVar(b)).n = 1

stmtLists()

# A template expands to such an expression, or to the bare call.
template viaCall(b: Box): untyped = get(b)
template viaStmts(b: Box): untyped =
  discard 0
  get(b)
template viaLocation(b: var Box): untyped =
  discard 0
  getVar(b)

proc templates() =
  var b = Box(c: Counter(n: 1))
  viaCall(b).n = 1
  viaStmts(b).n = 1
  bump viaStmts(b).n
  viaLocation(b).n = 1
  bump viaLocation(b).n

templates()

# A statement list expression ending in a module `let` is the `let` itself.
let fixed = Counter(n: 1)
template viaLet(): untyped =
  discard 0
  fixed

proc letThroughTemplate() =
  viaLet().n = 5

letThroughTemplate()
