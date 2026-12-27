# A `.readonlyView` binding stays read-only when it is reached through a
# field access or a template expansion (#3576): binding and reading are fine,
# a write is not.
type Box = object
  data: openArray[char]

func view(s: string): Box {.readonlyView.} =
  Box(data: s.toOpenArray())

proc field(s: string) =
  let box = view(s)
  var alias = box.data
  let first {.used.} = alias[0]
  alias[0] = 'X'

template wrap(s: string): untyped = s.toOpenArray()

proc expanded(s: string) =
  var alias = wrap(s)
  let first {.used.} = alias[0]
  alias[0] = 'X'

field("a long string that lives on the heap")
expanded("a long string that lives on the heap")
