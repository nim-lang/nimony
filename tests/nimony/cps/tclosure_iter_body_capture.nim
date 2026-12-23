## For-loop body over a `.closure` iterator contains a closure-proc
## call that captures from the enclosing proc's scope. Lambdalifting
## owns `.closure` iter corofor expansion (cps handles only
## `.passive`). The for-loop body is walked via lambdalifting's own
## `tre`, so capture rewriting — turning `accumulate(x)` from a bare
## call into its tuple-form with the env-arg, and rewriting `sum`
## inside `accumulate` to an env-field access — happens correctly
## inside the loop body.
##
## Also exercises the non-escaping-closure path: `accumulate` never
## leaves `outer`, so `outer`'s env stays on the stack
## (`needsHeap=false`). The captured-var rewrite in `tre`'s Symbol
## path must skip the `(deref ...)` wrap in this case — the env is
## the object itself, not a `ref` to it.

import std / syncio

iterator countup(a, b: int): int {.closure.} =
  var i = a
  while i <= b:
    yield i
    inc i

proc outer() =
  var sum = 0
  func accumulate(x: int) {.closure.} =
    sum += x
  for x in countup(1, 5):
    accumulate(x)
  echo sum

outer()

proc outerArg() =
  # a captured local in the iterator call's arguments, inside a closure
  # (nimony-bugs-fuzzers#40)
  var lo = 6
  proc run() {.closure.} =
    for x in countup(lo + 1, lo + 2):
      echo x
  run()

outerArg()

iterator one(): int {.closure.} =
  yield 1

proc loopVarCaptured() =
  # a closure capturing the loop variable itself (nimony-bugs-llms#629)
  for x in one():
    proc p() {.closure.} = echo x + 3
    p()

loopVarCaptured()
