# issue #3465: `p[]` on a proc must report an error, not crash nimsem
proc p(): int = 1

proc main() =
  discard p[]
