# Slice assignment in a staticContracts module: a guarded range proves, like the
# slice `[]`, and nothing is reported inside system's generic body.
{.feature: "staticContracts".}
import std/syncio

proc f(q: var seq[int]; a: int) =
  if a >= 0 and a + 1 < q.len:
    q[a .. a + 1] = @[5, 6]

proc g(q: var string; a: int) =
  if a >= 0 and a + 1 < q.len:
    q[a .. a + 1] = "xy"

var q = @[1, 2, 3, 4]
f(q, 1)
q[3 .. 2] = @[8] # an insertion: the range is empty
echo q.len
for x in q: echo x
var s = "abcdef"
g(s, 3)
echo s
