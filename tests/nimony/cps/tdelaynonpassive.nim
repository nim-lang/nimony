# `delay` builds the coroutine frame of its callee, which only a `.passive`
# routine has (#3442).

proc plain() = discard

proc inner() =
  let c = delay(plain())
  complete(c)

discard delay(plain())
inner()
