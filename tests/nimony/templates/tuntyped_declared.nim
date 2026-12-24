# `declared` in an untyped template sees the names that the template declares or
# that are visible only where it is declared.
import std/syncio
import deps/muntyped_declared

template locals() {.untyped.} =
  echo "before ", declared(x)
  let x = 1
  proc p() = discard
  echo "locals ", declared(x), " ", declared(p), " ", declared(nosuch)
  discard x
  p()
locals()
echo "caller ", declared(x), " ", declared(p)

echo "imported ", seesHelper()
