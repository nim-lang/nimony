# issue #3678: a forward declaration inside a routine is an error
proc main[T]() =
  proc h(x: int): int
  proc useIt(): int = h(1)
  proc h(x: int): int = x + 3
  discard useIt()
main[int]()

proc plain() =
  func inner(x: int): int
  func inner(x: int): int = x * 2
  discard inner(5)
plain()

proc innerGeneric() =
  proc even[U](x: U; k: int): int
  proc odd(k: int): int = even("a", k)
  proc even[U](x: U; k: int): int = k + 1
  discard odd(3)
innerGeneric()

template tmpl(n: int) =
  iterator it(): int
  iterator it(): int = yield n

proc fine() =
  # its implementation is elsewhere
  proc abs(x: cint): cint {.importc: "abs", header: "<stdlib.h>".}
  discard abs(-1'i32)
fine()
