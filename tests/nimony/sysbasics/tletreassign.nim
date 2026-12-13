
proc use(x: int) = discard

type
  MyEnum = enum
    valA, valB, valC

proc maine(e: MyEnum) =
  let x: int
  case e
  of valA:
    x = 4
  of valB:
    x = 5
  of valC:
    x = 6
  use x
  x = 9

maine(valA)

proc tupled =
  # a tuple destination assigns each `let` it names, once (llms#707)
  let a: int
  var b: int
  (a, b) = (1, 2)
  use a
  (a, b) = (3, 4)
  use a
  use b

tupled()
