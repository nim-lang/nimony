# An `openArray` is read-only and never becomes a `MutOpenArray`, which is what
# `var openArray` stands for (#3591, #2924).
type
  Box = object
    data: openArray[char]

proc poke(p: var openArray[char]) = p[0] = 'X'

proc fromString(s: var string) =
  poke(s)
  poke(toOpenArray(s, 0, 3))

proc fromVariable(s: string) =
  var view = s.toOpenArray()
  poke(view)

proc fromField(s: string) =
  var box = Box(data: s)
  poke(box.data)

proc fromBranch(s: string; c: bool) =
  var view = if c: s.toOpenArray() else: s.toOpenArray(1, 2)
  poke(view)

proc fromParam(a: openArray[char]) = poke(a)

func wrapped(s: string): openArray[char] = s.toOpenArray()
proc fromCall(s: string) = poke(wrapped(s))
