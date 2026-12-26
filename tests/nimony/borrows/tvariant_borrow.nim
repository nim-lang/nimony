# Storing to a discriminator leaves what is outside its `case` section alone.

type
  Kind = enum kA, kB
  V = object
    name: array[2, int]
    case k: Kind
    of kA: a: array[1, int]
    of kB: t: int
    case m: bool
    of true: u: array[2, int]
    of false: discard

proc plainField =
  var v = V(name: [1, 2], k: kA, a: [3], m: false)
  let view = toOpenArray(v.name)
  v.k = kB
  if view.len > 0: discard view[0]

proc otherSection =
  var v = V(name: [1, 2], k: kA, a: [3], m: true, u: [4, 5])
  let view = toOpenArray(v.u)
  v.k = kB
  if view.len > 0: discard view[0]

proc done =
  var v = V(name: [1, 2], k: kA, a: [3], m: false)
  block:
    let view = toOpenArray(v.a)
    if view.len > 0: discard view[0]
  v.k = kB
  v.t = 4

plainField()
otherSection()
done()
