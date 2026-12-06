# `weight` is declared next to `Tree`, but this module never imports
# `mrefbound1`: a nominal type does not put its module's routines in scope.
import std / syncio
import deps / mrefbound2

let t = makeTree()
echo t.weight
