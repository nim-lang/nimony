# Plants keep growing. New properties would need other plants: the reload is refused,
# and those there are go on as they were.
{.feature: "assumeSync".}   # only one thread uses the globals
import std / [syncio, os]

type Plant = object
  height: int

var fern = Plant(height: 1)
var rose = Plant(height: 1)

proc grow(p: var Plant; by: int) =
  p.height += by

proc draw(p: Plant): string =
  $p.height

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
