# A conversion or cast between types of the same representation is its
# operand's location, so it may be passed to a parameter taken by address.
import std/syncio

type
  Obj = object
    a, b, c, d: int
  DObj = distinct Obj
  Res = object
    id: int
    data: seq[int]
    x, y: int
  DRes = distinct Res
  Set3 = set[range[0..23]]
  DSet3 = distinct Set3
  DChars = distinct set[char]
  DSeq = distinct seq[int]

var destroyed {.threadvar.}: int

proc `=destroy`(r: Res) =
  if r.id != 0: inc destroyed
  `=destroy`(r.data)
proc `=wasMoved`(r: var Res) =
  r.id = 0
  `=wasMoved`(r.data)
proc `=copy`(a: var Res; b: Res) {.error.}

proc has(s: set[char]): bool = 'a' in s
proc first(o: Obj): int = o.a
proc at(o {.byref.}: Obj; p: pointer): bool = cast[uint](addr o) == cast[uint](p)
proc total(r: Res): int = r.id + r.data.len
proc size(a: openArray[int]): int = a.len
proc has3(s {.byref.}: Set3): bool = 23 in s
proc genLen[T](x: T): int = seq[T](@[x]).len

proc casts(k: int) =
  let chars = DChars({'a', 'b'})
  var s: Set3 = {}
  s.incl k
  s.incl 23
  let s3 = DSet3(s)
  var o = DObj(Obj(a: k))
  echo has(cast[set[char]](chars)), " ", first(cast[Obj](o)), " ", at(cast[Obj](o), addr o)
  echo card(cast[set[char]](chars)), " ", card(cast[Set3](s3)), " ", has3(cast[Set3](s3))

proc conversions(k: int) =
  echo size(seq[int](@[k])), " ", size(seq[int](DSeq(@[k, k])))
  echo card(set[char]({'a'})), " ", genLen(k)

proc owners(k: int) =
  let d = DRes(Res(id: k, data: @[k, k]))
  echo total(cast[Res](d)), " ", total(Res(DRes(Res(id: k + 1, data: @[k])))), " ", total(Res(d))

casts(7)
conversions(1)
owners(3)
echo destroyed
