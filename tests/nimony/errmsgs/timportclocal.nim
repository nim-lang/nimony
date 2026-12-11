# A routine's `importc`/`exportc` variable would name storage the routine does
# not own: it must be global (nimony-bugs-llms#521).
proc f(): cint =
  var e {.importc: "errno", header: "<errno.h>".}: cint
  e = 3
  let q {.exportc: "localQ".}: cint = e
  let g {.importc: "errno", header: "<errno.h>", global.}: cint
  result = q + g

discard f()

# a template's variable is checked where the template expands
template setErr(v: cint) =
  var e {.importc: "errno", header: "<errno.h>".}: cint
  e = v

setErr(9) # module level: a global

proc p() =
  setErr(3)

p()
