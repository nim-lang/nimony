# A routine that returns a `.readonlyView` result must be marked as
# `.readonlyView` itself, its caller cannot know otherwise (#3591).
type
  Box = object
    data: openArray[char]
    n: int

proc plain(s: string): openArray[char] = s.toOpenArray()

proc converted(s: string): openArray[char] = s

proc boxed(s: string): Box = Box(data: s.toOpenArray())

proc viaLocal(s: string): Box =
  var b = Box(data: s.toOpenArray())
  b.n = 3
  return b

proc viaResultField(s: string): Box =
  result = Box(data: [], n: 1)
  result.data = s.toOpenArray()
