# A set whose element type has negative values: element `v` is bit
# `v - min(low(T), 0)`, so each value gets its own bit inside the set's bytes
# and a constant set equals the run-time one. Types without negative values
# keep bit `v`.
import std/syncio

type
  E = enum ea = -2, eb, ec = 100
  R = range[-5..5]
  RN = range[-200 .. -1]
  F = enum f0 = 100, f1, f2
  Lower = range['a'..'z']

proc mkE(): set[E] =
  result = {}
  for x in [ea, ec]: result.incl x

proc mkF(): set[F] =
  result = {}
  for x in [f0, f2]: result.incl x

const ce = mkE()
const cf = mkF()

# a range has fewer values than its set has bits
proc mkR(): set[R] =
  result = {R(-5), R(5)}

const cr = mkR()

proc main =
  # a 13-byte set: the element's byte was indexed with cast[uint](-2) shr 3
  var e = ea
  let s = {e, ec}
  echo card(s), " ", sizeof(s), " ", e in s, " ", eb in s, " ", s == {ea, ec}
  # a 2-byte set: -5 and 3 shared a bit
  var a: R = -5
  var b: R = 3
  let r = {a}
  echo b in r, " ", a in r, " ", card(r)
  # no value >= 0: the set had size 0
  var x: RN = -5
  var y: RN = -3
  var n: set[RN] = {}
  incl n, x
  echo card(n), " ", sizeof(n), " ", x in n, " ", y in n
  excl n, x
  echo card(n), " ", card({x..y}), " ", {x..y} == {RN(-5) .. RN(-3)}
  # the result of a call evaluated at compile time
  echo card(ce), " ", ea in ce, " ", ec in ce, " ", eb in ce
  echo card(cr), " ", R(-5) in cr, " ", R(5) in cr, " ", R(0) in cr
  # no negative value: layout unchanged
  echo card(cf), " ", f2 in cf, " ", f1 in cf, " ", sizeof(set[F]), " ", sizeof(set[Lower])
main()
