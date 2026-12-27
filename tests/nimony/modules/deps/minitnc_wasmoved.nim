# Startup code that is only the `=wasMoved` of a global without a value: it
# writes the RTTI of an object. `Shape` is a root of its own, not derived
# from `RootObj`, so nothing but its RTTI makes it need one.
when defined(nimony):
  {.feature: "assumeSync".}
type
  Shape {.inheritable.} = object
    sides: int
  Square = object of Shape
var square: Square
proc hooked*(): int =
  result = square.sides + 1
  if square of Shape: inc result
