import std/assertions

func foo =
  var x = block: "?"

  assert x == "?"

foo()

func main =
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

  func check(s: Bytes) =
    discard

  check(m)


func test(): int {.discardable.} =
  result = 0

block:
  test()

block errors:
  break errors
