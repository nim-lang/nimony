# `-d:danger` compiles `assert` out, but not `doAssert`.
import std/[assertions, syncio]

proc called(calls: var int): bool =
  inc calls
  result = true

proc main() =
  var calls = 0
  assert called(calls), "not evaluated"
  doAssert called(calls), "holds"
  echo calls
  assert calls == 2, "not checked"
  doAssert calls == 2, "called once"
  echo "unreachable"

main()
