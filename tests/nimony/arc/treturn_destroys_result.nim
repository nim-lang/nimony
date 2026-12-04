# `return expr` is `result = expr; return result`: the old `result` is destroyed.
{.feature: "assumeSync".}
import std/syncio

type
  Obj = object
    id: int

var destroyed = 0
proc `=destroy`(o: Obj) =
  if o.id != 0: inc destroyed
func `=wasMoved`(o: var Obj) = o.id = 0

func mk(i: int): Obj = Obj(id: i)

func retValue(): Obj =
  result = mk(1)
  return mk(2)

func retLocal(): Obj =
  result = mk(1)
  let x = mk(2)
  return x

func retUnassigned(c: bool): Obj =
  if c:
    return mk(2) # `result` holds nothing yet
  result = mk(1)

template check(call: untyped) =
  destroyed = 0
  block:
    let r: Obj = call
    echo r.id
  echo destroyed

check retValue()
check retLocal()
check retUnassigned(true)
