import std/assertions

proc foo =
  var x = block: "?"

  assert x == "?"

foo()

proc main =
  block endLess:
    let s {.used.} = 12
    break endLess

  block endLess:
    let s {.used.} = 12
    break endLess

main()

block:
  type
    Bytes = distinct int

  var s = 22
  var m = Bytes(s)
  assert int(m) == 22

  proc check(s: Bytes) =
    discard

  check(m)


proc test(): int {.discardable.} =
  result = 0

block:
  test()

block errors:
  break errors
