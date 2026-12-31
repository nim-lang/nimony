# A store to a discriminator leaves what is outside its `case` section alone,
# and a store to a field of a branch leaves the other fields of it alone.

import std/assertions

type
  Kind = enum kA, kB
  V = object
    name: array[2, int]
    case k: Kind
    of kA:
      a: array[1, int]
      seen: bool
    of kB: t: int
    case m: bool
    of true: u: array[2, int]
    of false: discard

proc plainField(v: var V) =
  let view = toOpenArray(v.name)
  v.k = kB
  if view.len > 0: assert view[0] == 1

proc otherSection(v: var V) =
  let view = toOpenArray(v.u)
  v.k = kB
  if view.len > 0: assert view[0] == 4

proc sameBranch(v: var V) =
  for x in v.a:
    v.seen = x == 3

proc viewEnded(v: var V) =
  block:
    let view = toOpenArray(v.a)
    if view.len > 0: assert view[0] == 3
  v.k = kB
  v.t = 4

proc fill(a: var array[1, int]): Kind =
  a[0] = 6
  result = kA

proc destination(s: var seq[V]; i: int) =
  # `fill` writes to the branch, which leaves the discriminator alone
  s[i].k = fill(s[i].a)
  assert s[i].k == fill(s[i].a)

proc make(): V = V(name: [1, 2], k: kA, a: [3], seen: false, m: true, u: [4, 5])

var v = make()
sameBranch v
assert v.seen
plainField v
v = make()
otherSection v
v = make()
viewEnded v
assert v.t == 4
var s = @[make()]
destination s, 0
assert s[0].a[0] == 6
