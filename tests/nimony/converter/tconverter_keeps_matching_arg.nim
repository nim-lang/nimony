import std/assertions

type Box[N: static[int]] = object
  value: int

converter toBox[N: static[int]](x: int): Box[N] = Box[N](value: x + N)
converter retag[N: static[int]](x: Box[17]): Box[N] = Box[N](value: x.value + 100)

proc both(x, y: Box[17]): int = x.value + y.value

let ready = Box[17](value: 1)
assert both(3, ready) == 21
assert both(ready, 3) == 21
assert both(y = ready, x = 3) == 21
