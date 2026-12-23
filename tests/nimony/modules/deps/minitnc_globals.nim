# Startup code that is no top-level statement: a computed initializer, and
# one of a routine's `.global`, which runs before the module's statements.
when defined(nimony):
  {.feature: "assumeSync".}
proc f(): int = 40 + 2
var g* = f()
proc counter*(): int =
  var c {.global.} = f()
  inc c
  result = c
