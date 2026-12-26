import std/assertions

type
  Box[N: static[int]] = object
    value: int
  Ordinary = object
    value: int

converter toBox[N: static[int]](x: int): Box[N] = Box[N](value: x + N)
converter toOrdinary(x: int): Ordinary = Ordinary(value: x)

proc choose(x: Box[17]): int = x.value
proc choose(x: Ordinary): int = x.value
assert not compiles(choose(3))

proc takesBox(x: Box[17]): int = x.value
assert takesBox(3) == 20

converter fromText[N: static[int]](x: string): Box[N] = Box[N](value: N)
converter fromText17(x: string): Box[17] = Box[17](value: x.len)
let fromTextValue: Box[17] = "abc"
assert fromTextValue.value == 3

type Other = object
converter toOther(x: int): Other = Other()
proc tied(x: Ordinary): int = 1
proc tied(x: Other): int = 2
proc tied(x: Box[17]): int = 3
assert not compiles(tied(3))
