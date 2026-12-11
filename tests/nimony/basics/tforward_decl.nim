## Test forward declarations

# Forward declaration
func foo(): int

func bar(): int =
  result = foo()  # Call forward declared proc

# Implementation
func foo(): int =
  result = 42

type Base = ref object of RootObj
method meth(x: Base): int {.base.}
iterator count(): int
func setOut(x: out int)
func stop() {.noreturn.}
func clamp(x: int): int {.ensures: 0 <= result.}
func exported*(): int
when true:
  func inWhen(): int
when false:
  proc neverImplemented(): int
proc fromInclude(): int
include deps / forward_decl_include
func fromIncluder(): int = 20

method meth(x: Base): int {.base.} = 3
iterator count(): int =
  yield 4
func setOut(x: out int) = x = 5
func stop() {.noreturn.} =
  while true: discard
func clamp(x: int): int {.ensures: 0 <= result.} = (if x < 0: 0 else: x)
func exported*(): int = 6
func inWhen(): int = 7

# Test
import std/assertions
assert foo() == 42
assert bar() == 42
assert Base().meth == 3
for i in count(): assert i == 4
var v: int
setOut(v)
assert v == 5
assert clamp(-3) == 0
assert exported() == 6
assert inWhen() == 7
assert fromInclude() == 21
assert fromIncluder() == 20
if v == 0: stop()
