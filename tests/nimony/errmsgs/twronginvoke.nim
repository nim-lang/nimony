type
  GObj[T] = ref object
    data: T

  AObj = ref object
    data: string

proc main =
  var obj {.used.} = BGObj[string](data: "abc")

  var a {.used.} = AObj(data: "abc")

  var objB {.used.} = GObj[int](data: 456)

main()
