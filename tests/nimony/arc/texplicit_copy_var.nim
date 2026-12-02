import std/syncio

# llms#457: a hook-less `=copy`/`=sink` into a `var` parameter
proc copyIt(a: var int; b: int) {.noinline.} =
  `=copy`(a, b)

proc sinkIt(a: var int; b: int) {.noinline.} =
  `=sink`(a, b)

var g = 1
copyIt(g, 2)
echo g
sinkIt(g, 3)
echo g
