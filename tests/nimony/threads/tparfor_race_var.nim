## A call that takes an outer variable by `var` is a write the plugin cannot
## see; its `{.readonlyObligation.}` has `derefs` report it.
import std / [parfor, syncio]

proc bump(x: var int) = inc x

proc main =
  var total = 0
  var x: array[10, int] = [0, 0, 0, 0, 0, 0, 0, 0, 0, 0]
  for i in 0 ||< 10:
    bump total
    x[i] = i
  echo total

main()
