# a nested proc that captures NOTHING but calls a capturing sibling still
# needs the environment forwarded to it (issue #2378)
import std/syncio

proc runIt(k: int) =
  func isK(n: int): bool {.closure.} = n == k
  proc probe(n: int) {.closure.} =
    echo "result=", isK(n)
  probe(3)

proc transitive(k: int) =
  func leaf(n: int): bool {.closure.} = n == k
  func mid(n: int): bool {.closure.} = leaf(n)
  func top(n: int): bool {.closure.} = mid(n)
  echo "transitive=", top(3)

proc asValue(k: int) =
  # the sibling is used as a VALUE, not called directly
  func isK(n: int): bool {.closure.} = n == k
  proc probe(n: int) {.closure.} =
    let f: proc (n: int): bool {.closure.} = isK
    echo "asValue=", f(n)
  probe(3)

proc noCapture() =
  # neither sibling needs an environment: no env parameter must appear
  func a(): int = 4
  func b(): int = a() + 1
  echo "plain=", b()

proc main() =
  runIt(3)
  transitive(3)
  asValue(3)
  noCapture()

main()
