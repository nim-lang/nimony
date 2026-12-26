# A clock that never stops. Start it, edit a step into the next one, reload:
# the count goes on, only what is shown changes.
{.feature: "assumeSync".}   # only one thread uses the globals
import std / [syncio, os]

var ticks = 0

proc show() =
  echo "tick ", ticks

proc main() =
  while true:
    ticks += 1
    show()
    flushFile stdout
    sleep 20

main()
