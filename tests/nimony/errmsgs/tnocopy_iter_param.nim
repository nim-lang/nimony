# A `.closure` iterator keeps a `=dup` of a by-value parameter while the caller
# runs on; a type that has none is refused there, as a `sink` parameter (which
# moves) is not.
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
iterator w(x: W): int {.closure, sideEffect.} =
  yield x.u.p
iterator s(u: sink U): int {.closure, sideEffect.} =
  yield u.p

proc main =
  for x in c(U(p: 1)): discard x
  for x in w(W(u: U(p: 3))): discard x
  for x in s(U(p: 4)): discard x
main()
