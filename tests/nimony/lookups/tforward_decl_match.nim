import std / [assertions, syncio]

# Forward declarations matched with their implementations by tokens:
# generic params, param names and defaults, return type. Pragmas need not
# be repeated.

proc g[T](x: T): T
func h(x: int; y = 3): int {.inline.}

proc useBoth(): int = g(4) + h(1)

proc g[T](x: T): T = x
func h(x: int; y = 3): int = x + y

func outer(): int =
  func inner(x: int): int
  func inner(x: int): int = x * 2
  result = inner(5)

func other(): int =
  # same name and signature as `outer`'s forward decl, different scope
  func inner(x: int): int = x * 3
  result = inner(5)

proc parity(n: int): string =
  # nested forward decl called before its implementation
  proc isEven(k: int): bool
  proc isOdd(k: int): bool =
    result = if k == 0: false else: isEven(k - 1)
  proc isEven(k: int): bool =
    result = if k == 0: true else: isOdd(k - 1)
  result = if isEven(n): "even" else: "odd"

assert parity(7) == "odd"
assert parity(10) == "even"
assert useBoth() == 8
assert outer() == 10
assert other() == 15
echo "OK"
