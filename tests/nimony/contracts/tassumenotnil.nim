# `x != nil` in a contract or an `assume` is a fact about nil: a call after it
# used to crash nimsem.

type Node = ref object
  val: int

proc touch() = discard
proc needs(n: Node): int = n.val

proc viaRequires(n: nil Node): int {.requires: n != nil.} =
  touch()
  result = needs(n)

proc swapped(n: nil Node): int {.requires: nil != n.} =
  touch()
  result = needs(n)

proc viaAssume(n: nil Node): int =
  {.assume: n != nil.}
  touch()
  result = needs(n)

proc both(a, b: nil Node): int {.requires: a != nil and b != nil.} =
  touch()
  result = needs(a) + needs(b)

let n = Node(val: 1)
discard viaRequires(n) + swapped(n) + viaAssume(n) + both(n, n)
