# The lower end of a range field is found through a chain of facts, like the
# upper end.
{.feature: "staticContracts".}
import std/syncio

type D = object
  b: range[-10 .. 10]
  y: range[5 .. 9]

proc lower(d: D) =
  if d.y <= d.b:
    {.assert: 0 <= d.b.}
    {.assert: 5 <= d.b.}
    echo "lower"

proc upper(d: D) =
  if d.b <= d.y:
    {.assert: d.b <= 9.}
    echo "upper"

lower D(b: 8, y: 6)
upper D(b: 8, y: 9)
