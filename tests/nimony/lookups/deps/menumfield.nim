type Foo* = enum
  cmdEnd

func useFoo() =
  let a1 = cmdEnd
  let a2 {.used.}: Foo = a1
  let b1 = Foo.cmdEnd
  let b2 {.used.}: Foo = b1
