# Startup code that is only the `=wasMoved` of a global without a value, for
# a type that gets its hooks after the global is declared: a template expands
# to them, so sem registers them once it is past the global.
when defined(nimony):
  {.feature: "assumeSync".}
type
  Late = object
    x: int
var late: Late
template lateHooks() =
  proc `=wasMoved`(v: var Late) = v.x = 5
  proc `=destroy`(v: Late) = discard
lateHooks()
proc lateHook*(): int = late.x
