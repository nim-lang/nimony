# `delay` builds the coroutine frame of its callee, which only a `.passive`
# routine or proc type has (#3442).

proc plain() = discard

proc inner() =
  let c = delay(plain())
  complete(c)

discard delay(plain())
inner()

let p: proc () {.nimcall.} = plain
discard delay(p())
