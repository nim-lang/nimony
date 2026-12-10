# A view stored in an object, a tuple or a conversion keeps borrowing its
# source, and so does a view (or a type that holds one) returned from a call:
# like a `var T` result it borrows from the first argument.

type
  Reader = object
    data: openArray[int]
    pos: int
  D = distinct openArray[int]

func reader(data: openArray[int]): Reader = Reader(data: data, pos: 0)
func half(a: openArray[int]): openArray[int] = a.toOpenArray(0, 1)

proc viaCall =
  var s = @[1, 2, 3]
  let r = reader(s)
  s.add 4
  discard r.data[0]

proc viaViewCall =
  var s = @[1, 2, 3]
  let r = half(s)
  s.add 4
  discard r[0]

proc viaObject =
  var s = @[1, 2, 3]
  let r = Reader(data: toOpenArray(s), pos: 0)
  s.add 4
  discard r.data[0]

proc viaTuple =
  var s = @[1, 2, 3]
  let t = (1, toOpenArray(s))
  s.add 4
  discard t[1][0]

proc viaDistinct =
  var s = @[1, 2, 3]
  let d = D(toOpenArray(s))
  s.add 4
  discard d

proc escapes(): Reader =
  var s = @[1, 2, 3]
  result = Reader(data: toOpenArray(s), pos: 0)

viaCall()
viaViewCall()
viaObject()
viaTuple()
viaDistinct()
discard escapes()
