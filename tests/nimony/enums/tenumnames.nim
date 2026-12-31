import std/syncio

type
  Direction = enum
    Left
    Right

  Edge = enum
    Left
    Top


proc direction(dir: Direction) =
  echo dir

proc edge(edge: Edge) =
  echo edge


direction Direction.Left
direction Right
edge Edge.Left
edge Top

proc p(e: Edge) =
  case e
  of Left: echo "Left edge"
  of Top: echo "Top edge"

p Left
p Top

# the choice next to an argument that needs a generic converter
proc Right(x: bool) = echo x # `Right` is an enum field and a proc
proc turn(steps: openArray[int]; dir: Direction) = echo steps.len, " ", dir
proc trim(edge: Edge; widths: var openArray[int]) = echo widths.len, " ", edge

var widths = [1, 2, 3]
turn([1, 2], Left)
turn(widths, Right)
trim(Left, widths)
