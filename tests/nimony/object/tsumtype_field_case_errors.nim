# #3424: a binding of a `let`'s field cannot be written through.
type
  Opt = object
    case
    of None:
      discard
    of Some:
      val: int
  Holder = object
    opt: Opt

proc main =
  let k = Holder(opt: Opt.Some(val: 1))
  case k.opt
  of Some(x):
    x = 7
  of None(): discard

main()
