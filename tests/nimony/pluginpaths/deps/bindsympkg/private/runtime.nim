type
  Box* = object
    value*: int

func makeBox*(): Box =
  result = Box(value: 42)

func accept*(box: Box) =
  discard box.value
