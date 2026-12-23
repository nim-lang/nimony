type Fn* = ref proc (x: int): int {.nimcall.}

proc toRef*[T](x: T): ref T =
  new result
  result[] = x

proc addHundred*(): Fn =
  new result
  result[] = proc (x: int): int {.nimcall.} = x + 100
