# `nimony doc` parses with nifler: a declaration nested in a type or value (a
# `var`/`let`/`const` in a block or proc literal) must not retag the
# declarations after it
var
  a* = (block: (const k = 1; k))
  b* = 2

proc p*(cb: proc () = (proc () = (var z = 1; discard z)); y: int) = discard

type
  O* = object
    case k: bool
    of false:
      x: int
      cb: proc (): int = (proc (): int = (let z = 1; z))
      e: int
    of true:
      w: int

let
  (t1*, t2*) = (block: (var z = 1; (z, z)))
  c* = 2
let
  (d*, (e*, f*)) = (block: (var z = 1; (z, (z, z))))
