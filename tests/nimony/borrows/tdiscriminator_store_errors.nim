# A store to a discriminator ends the branch that a view points into.

type
  Kind = enum kA, kB, kC
  Base = object of RootObj
    case tag: Kind
    of kA: xs: array[2, int]
    else: other: int
  Derived = object of Base
  Sym = object
    body: int
  V = object
    case k: Kind
    of kA: a: array[1, string]
    of kB:
      case inner: bool
      of true: b: array[2, int]
      of false: t: int
    of kC: syms: seq[Sym]
  SinkV = sink V

proc direct =
  var v = V(k: kA, a: ["abc"])
  let view = toOpenArray(v.a)
  v.k = kC
  if view.len > 0: discard view[0]

proc nested(v: var V) =
  let view = toOpenArray(v.b)
  v.inner = false
  if view.len > 0: discard view[0]

proc outer(v: var V) =
  let view = toOpenArray(v.b)
  v.k = kC
  if view.len > 0: discard view[0]

proc inherited(d: var Derived) =
  let view = toOpenArray(d.xs)
  d.tag = kB
  if view.len > 0: discard view[0]

proc iterated(v: var V) =
  for x in v.a:
    v.k = kC
    discard x.len

proc viaRef(r: ref V) =
  let view = toOpenArray(r.a)
  r.k = kC
  if view.len > 0: discard view[0]

proc sinkParam(v: sink V) =
  let view = toOpenArray(v.a)
  v.k = kC
  if view.len > 0: discard view[0]

proc sinkRef(r: sink (ref V)) =
  let view = toOpenArray(r.a)
  r.k = kC
  if view.len > 0: discard view[0]

proc sinkOwned(r: sink (owned (ref V))) =
  let view = toOpenArray(r.a)
  r.k = kC
  if view.len > 0: discard view[0]

proc aliasedSink(v: SinkV) =
  let view = toOpenArray(v.a)
  v.k = kC
  if view.len > 0: discard view[0]

proc setKind(k: var Kind): int =
  k = kB
  result = 5

proc clear(k: var Kind; s: openArray[string]) =
  k = kB

proc varArg(v: var V) =
  let view = toOpenArray(v.a)
  discard setKind(v.k)
  if view.len > 0: discard view[0]

proc sameCall(v: sink V) =
  clear v.k, toOpenArray(v.a)

proc destination(v: sink V) =
  # the address of `v.syms[0]` is taken before `setKind` ends the branch
  v.syms[0].body = setKind(v.k)
