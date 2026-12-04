import mgetclosure

func passClosure*(): proc (): int {.closure.} =
  var c = getClosure()
  result = c
