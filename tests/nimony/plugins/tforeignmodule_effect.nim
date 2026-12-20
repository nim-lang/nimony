import std/syncio
import deps/mforeignmodule_logmod

# A tagged routine may call a tagged routine of an imported module and may name
# its effect type; an untagged one may call an untagged imported routine.
proc loud(x: int): int {.tags: [LogEffect].} =
  var witness {.used.}: LogEffect
  logIt("loud")
  result = x

proc quiet(x: int): int =
  plainIt("quiet")
  result = x

{.plugin: "deps/mforeignmodule_effect".}
let a = loud(1)
let b = quiet(2)
echo a, " ", b
