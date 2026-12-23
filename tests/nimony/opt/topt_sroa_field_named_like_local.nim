# Scalar replacement of a local whose name is also the name of a field that its own
# initializer reads.
#
# Repro:   bin/nimony c -r --opt:speed tests/nimony/opt/topt_sroa_field_named_like_local.nim
# Expected (see .output):
#     3 7
#     5
#
# A field symbol and a local spelled the same share one SymId (`inner.0` below is both
# the local and the field `Outer.inner`). `emitRewritten` copies the initializer of the
# replaced local and rewrites every use of a replaced aggregate in it. For a
# `(dot X f)` whose `X` is NOT a replaced aggregate, it used to recurse into every
# child, the field symbol included, so `o.inner` had its field slot replaced by the
# rebuilt value of the local `inner`: `(dot o (oconstr …))`. The next pass that asked
# for that node's type (CSE's alias analysis, via `typenav.getTypeImpl`) died with
# `symId on TagLit`. Only the object of a `dot` is an expression; the field and the
# inheritance depth must be copied as they are.

import std / syncio

type
  Inner = object
    lo, hi: int
  Outer = object
    inner: Inner

proc fresh(x: int): Inner {.noinline.} = Inner(lo: x, hi: 0)

proc pick(o: ptr Outer; flag: bool): int {.noinline.} =
  # The local `inner` reads the field `inner` in its initializer.
  let inner =
    if flag: fresh(7)
    else: o.inner
  inner.lo + inner.hi

proc nested(o: ptr Outer): int {.noinline.} =
  # The same through a constructor: the initializer of the replaced local reads a field
  # of the same name on an unrelated object.
  let inner = Inner(lo: o.inner.hi, hi: o.inner.lo)
  inner.lo + inner.hi + inner.lo

var o = Outer(inner: Inner(lo: 1, hi: 2))
echo pick(addr o, false), " ", pick(addr o, true)
echo nested(addr o)
