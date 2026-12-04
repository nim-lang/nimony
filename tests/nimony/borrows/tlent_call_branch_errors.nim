# A `lent` or `var` call result borrows its first argument until it is read, so
# a branch of an `if`/`case` expression cannot take that location by value in
# between, also not inside a constructor or a local's initializer: storing the
# value may move it, like a `sink` argument.

type
  R = object
    id: int
  W = object
    r: R
  RO = ref W

proc `=destroy`(x: R) = discard
proc `=wasMoved`(x: var R) = x.id = 0
proc takeLent(x: var R): lent R = x
proc takeVar(x: var R): var R = x
proc comb(a, b: R): int = a.id + b.id
proc combw(a: R; b: W): int = a.id + b.r.id
proc combs(a: R; b: seq[R]): int = a.id + b.len
proc combro(a: R; b: RO): int = a.id + b.r.id

proc main(c: bool; k: int) =
  var q = R(id: 2)
  var x = R(id: 1)
  discard comb(takeLent(x), (if c: q else: x))
  discard comb(takeLent(x), (case k
    of 0: q
    else: x))
  discard comb(takeVar(x), (if c: q else: x))
  discard combw(takeLent(x), (if c: W(r: q) else: W(r: x)))
  discard comb(takeLent(x), (if c: q else: (var y = x; y)))
  discard combs(takeLent(x), (if c: @[q] else: @[x]))
  discard combro(takeLent(x), (if c: RO(r: q) else: RO(r: x)))
  # The borrow is read before the branch takes `x`.
  discard comb(takeLent(x), q)
  discard comb(q, (if c: q else: x))

main(false, 1)
