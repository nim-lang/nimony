# A forward-declared routine with an `out` parameter: its implementation is
# what the initialization check reads.
import std/syncio
func g(x: out int)
func g(x: out int) = x = 3
var v: int
g(v)
echo v
