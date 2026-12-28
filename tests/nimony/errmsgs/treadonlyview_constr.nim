# A `.readonlyView` result stays read-only when it is stored in an object, a
# tuple or an array (#3591): every write below goes to the string's buffer.
type
  Box = object
    data: openArray[char]
    n: int

proc direct(s: string) =
  var box = Box(data: s.toOpenArray())
  box.data[0] = 'X'

proc converted(s: string) =
  var box = Box(data: s)
  box.data[0] = 'X'

proc fieldAlias(s: string) =
  var box = Box(data: s.toOpenArray())
  var alias = box.data
  alias[0] = 'X'

proc copied(s: string) =
  var box = Box(data: s.toOpenArray())
  var other = box
  other.data[0] = 'X'

proc fieldStore(s: string; w: var openArray[char]) =
  var box = Box(data: w)
  box.data = s.toOpenArray()
  box.data[0] = 'X'

proc inTuple(s: string) =
  var t = (s.toOpenArray(), 1)
  t[0][0] = 'X'

proc inArray(s: string) =
  var a = [s.toOpenArray(), s.toOpenArray()]
  a[0][0] = 'X'

proc poke(b: var Box) = b.data[0] = 'X'

proc asVarArg(s: string) =
  var box = Box(data: s.toOpenArray())
  poke(box)

# the caller of `intoVarParam` would not see the restriction:
proc intoVarParam(b: var Box; s: string) =
  b.data = s.toOpenArray()

proc wholeVarParam(b: var Box; s: string) =
  b = Box(data: s.toOpenArray())
