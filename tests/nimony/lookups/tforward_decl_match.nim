import std / [assertions, syncio]

# Forward declarations matched with their implementations by tokens:
# generic params, param names and defaults, return type. Pragmas need not
# be repeated.

proc g[T](x: T): T
func h(x: int; y = 3): int {.inline.}

proc useBoth(): int = g(4) + h(1)

proc g[T](x: T): T = x
func h(x: int; y = 3): int = x + y

block:
  func inner(x: int): int
  func inner(x: int): int = x * 2
  assert inner(5) == 10

block:
  # same name and signature as the forward decl above, different scope
  func inner(x: int): int = x * 3
  assert inner(5) == 15

assert useBoth() == 8
echo "OK"
