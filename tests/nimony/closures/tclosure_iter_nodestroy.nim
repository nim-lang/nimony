import std/syncio

# llms#1135: a `for` loop over a closure iterator in a `.nodestroy` proc
proc sum(f: iterator (): int {.closure.}): int {.nodestroy.} =
  result = 0
  for a in f(): result = result + a

proc captured(n: int): int {.nodestroy.} =
  let k = n
  iterator it(): int {.closure.} =
    yield k
    yield k + 1
  result = 0
  for a in it(): result = result + a

proc main() =
  let k = 10
  iterator it(): int {.closure.} =
    yield k
    yield k + 1
  echo sum(it)
  echo captured(3)

main()
