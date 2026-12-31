# issue #3687: `{.invariant.}`, `{.assert.}` and `{.assume.}` produce no code,
# not even the copies that evaluating their operands would need.
import std / [leanspec, syncio]
{.feature: "externalProofs".}

type
  Tracked = object
    len: int

var copies = 0

proc `=destroy`(x: Tracked) = discard
proc `=wasMoved`(x: var Tracked) = x.len = 0
proc `=dup`(x: Tracked): Tracked =
  {.cast(assumeSync).}: inc copies
  result = Tracked(len: x.len)
proc `=copy`(dest: var Tracked; src: Tracked) =
  {.cast(assumeSync).}: inc copies
  dest.len = src.len

func same(x: Tracked): Tracked = x

proc run(s: var Tracked) =
  var i = 0
  while i < 3:
    {.invariant: 0 <= i and s.len == old(s).len.}
    {.assert: same(s).len == s.len.}
    {.assume: same(s).len >= 0.}
    if i == 1:
      {.assert: old(s).len == s.len.}
    inc i

var a = Tracked(len: 3)
run(a)
echo "copies: ", copies
let b = same(a) # a real call does copy
echo "copies: ", copies, " ", b.len
