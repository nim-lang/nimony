# The target OS is not the host's (`nimony.args`): a `const` that calls a
# routine is evaluated by a program built for the host.
type C = object
  r, g: uint8
proc mk(r, g: uint8): C = C(r: r, g: g)
const X = mk(1, 2)
when X.g != 2: {.error: "wrong value".}
var y = X
discard y
