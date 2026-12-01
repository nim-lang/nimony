type
  Color1 = enum
    Red1, Blue1, Green1


proc fooColor =
  let m {.used.} = $Blue1
