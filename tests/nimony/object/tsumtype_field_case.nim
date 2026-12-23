import std/syncio
# #3424: a `case` over a sum-typed field binds the field, not a copy of it.

var hooks {.threadvar.}: int

type
  Payload = object
    v: int
  Opt = object
    case
    of None:
      discard
    of Some:
      val: int
  POpt = object
    case
    of PNone:
      discard
    of PSome:
      p: Payload
  Holder = object
    opt: Opt
    popt: POpt
  Outer = object
    h: Holder
    arr: array[2, Opt]

proc `=copy`(dst: var Payload; src: Payload) =
  inc hooks
  dst.v = src.v
proc `=dup`(src: Payload): Payload =
  inc hooks
  result = Payload(v: src.v)

proc readOnly(h: Holder) =
  for i in 0..2:
    case h.popt
    of PSome(x): discard x.v
    of PNone(): discard

var counter {.threadvar.}: int
proc idx(): int =
  inc counter
  result = 1

proc main =
  var h = Holder(opt: Opt.Some(val: 1))
  case h.opt
  of Some(x): x = 5
  of None(): discard
  case h.opt
  of Some(x): echo "h.opt holds ", x
  of None(): discard

  var o = Outer(h: Holder(opt: Opt.Some(val: 2)))
  o.arr[1] = Opt.Some(val: 3)
  case o.h.opt
  of Some(x): x = 20
  of None(): discard
  case o.arr[idx()]
  of Some(x): x = 30
  of None(): discard
  echo "o.h.opt ", (case o.h.opt
    of Some(x): x
    of None(): -1)
  case o.arr[1]
  of Some(x): echo "o.arr[1] holds ", x, " idx calls ", counter
  of None(): discard

  let p = addr o
  case p[].h.opt
  of Some(x): x = 40
  of None(): discard
  case o.h.opt
  of Some(x): echo "via ptr ", x
  of None(): discard

  var s = @[Opt.Some(val: 7)]
  case s[0]
  of Some(x): x = 70
  of None(): discard
  case s[0]
  of Some(x): echo "seq ", x
  of None(): discard

  let hh = Holder(popt: POpt.PSome(p: Payload(v: 3)))
  hooks = 0
  readOnly(hh)
  echo "hooks ", hooks

main()
