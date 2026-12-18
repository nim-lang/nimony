import std/syncio

# A pushed foreign-symbol pragma is for the section's routines and module-level
# declarations, not for a routine's own variables (nimony-bugs-llms#900).
{.push exportc.}
var gx: cint = 4 # module level: exported as `gx`
proc f(): cint =
  var x: cint = 2
  result = x + 1
{.pop.}

{.push importc, header: "<stdlib.h>".}
proc abs(x: cint): cint
template absPlus(a: cint): cint =
  var t: cint = abs(a)
  t + 1
{.pop.}

var gxC {.importc: "gx", nodecl.}: cint
echo f(), " ", absPlus(-2), " ", gxC
