# Plants keep growing. New properties would need other plants: the reload is refused,
# and those there are go on as they were.
{.feature: "assumeSync".}   # only one thread uses the globals
import std / [syncio, os]

type
  Color = enum green, yellow, red
  Plant = object
    fruits: int
    height: int
    color: Color

var fern = Plant(height: 1)
var rose = Plant(height: 1)

proc grow(p: var Plant; by: int) =
  p.height += by
  if p.color == red: p.fruits += 1

proc draw(p: Plant): string =
  $p.color & " " & $p.height & " with " & $p.fruits & " fruits"

proc day() =
  grow fern, 1
  grow rose, 3
  echo "fern ", draw(fern), ", rose ", draw(rose)
  flushFile stdout

proc main() =
  while true:
    day()
    sleep 20

main()
