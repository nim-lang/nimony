# Only the variable that is compared with nil is known not to be nil.

type Node = ref object
  val: int

proc touch() = discard
proc needs(n: Node): int = n.val

proc other(a, b: nil Node): int {.requires: a != nil.} =
  touch()
  result = needs(b)
