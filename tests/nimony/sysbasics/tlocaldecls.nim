import std/syncio

type Int = int


type Object = object
  a, b: int

block:
  type Int = int


  type Object = object
    a, b: int

  var s: Int = 10
  var obj = Object(a: 1, b: 2)

func foo =
  type Int2 = int

  type Object2 = object
    a, b: int
  const Six = 6
  var a {.used.}: Int2 = Six
  var s {.used.}: Int = 10
  var obj {.used.} = Object(a: 1, b: 2)
  var obj2 {.used.} = Object2(a: 1, b: 2)

foo()
