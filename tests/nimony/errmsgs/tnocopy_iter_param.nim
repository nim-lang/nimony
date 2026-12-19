# A `.closure` or `.passive` iterator's frame keeps a `=dup` of a by-value
# parameter while the caller runs on; a type that has none is refused there,
# as a `sink` parameter (which moves) would not be.
type
  U = object
    p: int
  W = object
    u: U
proc `=destroy`(u: U) = discard
proc `=wasMoved`(u: var U) = u.p = 0
proc `=copy`(d: var U; s: U) {.error.}
proc `=dup`(s: U): U {.error.}

iterator c(u: U): int {.closure, sideEffect.} =
  yield u.p
iterator p(u: U): int {.passive, sideEffect.} =
  yield u.p
iterator w(x: W): int {.passive, sideEffect.} =
  yield x.u.p
iterator s(u: sink U): int {.passive, sideEffect.} =
  yield u.p

proc main =
  for x in c(U(p: 1)): discard x
  for x in p(U(p: 2)): discard x
  for x in w(W(u: U(p: 3))): discard x
  for x in s(U(p: 4)): discard x
main()
