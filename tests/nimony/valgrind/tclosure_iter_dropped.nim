# An iterator value that goes away while its iterator is parked at a `yield`
# destroys the iterator's locals and runs none of its code: the loop whose
# variable it yielded into is gone, so a `finally` here could write a value or
# an error into dead memory. A loop that names the iterator closes it itself,
# and there the `finally` runs, also when that loop is in a dropped iterator.
import std/syncio

type Tracked = object
  name: string
func `=wasMoved`(x: var Tracked) {.nodestroy, inline.} = zeroMem(addr x, sizeof(x))
func `=destroy`(t: Tracked) {.noSideEffect.} =
  if t.name.len > 0:
    {.cast(noSideEffect).}: echo "  destroy ", t.name

proc shut(file: string) {.raises.} =
  echo "  shut ", file
  raise IOError

iterator lines(files: seq[string]): string {.closure, raises, sideEffect.} =
  let t {.used.} = Tracked(name: "local of lines")
  for f in files.items:
    try:
      try: yield "a line of the file " & f
      finally: shut f
    except: echo "  cannot shut ", f

iterator rows(n: int): int {.closure, raises, sideEffect.} =
  let t {.used.} = Tracked(name: "local of rows")
  try:
    yield n
    yield n + 1
  finally: shut "rows"

proc first(v: iterator (n: int): int {.closure, raises.}) {.raises.} =
  for x in v(7):
    echo x
    break

iterator numbered(files: seq[string]): string {.closure, raises, sideEffect.} =
  let t {.used.} = Tracked(name: "local of numbered")
  try:
    for l in lines(files): yield "1: " & l
  finally: shut "numbered"

proc main {.raises.} =
  block:
    let v = lines
    for l in v(@["one.txt", "two.txt"]):
      echo l
      break
    echo "dropping lines"
  block:
    let v = rows
    first v
    echo "dropping rows"
  block:
    let v = numbered
    for l in v(@["three.txt"]):
      echo l
      break
    echo "dropping numbered"
  for l in lines(@["one.txt", "two.txt"]):
    echo l
    break
  echo "end"
try: main()
except: echo "unexpected"
