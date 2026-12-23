type
  Base {.pure, inheritable.} = object
    name: string
  CopyOnly = object
    value: int
  DupOnly = object
    value: int
  SinkOnly = object
    value: int
  TraceOnly = object
    value: int
  Place = object
    base: nil ptr Base
    payload: CopyOnly
    dup: DupOnly
    sink: SinkOnly
    trace: TraceOnly
    link {.cursor.}: nil ref int

proc `=copy`(dest: var CopyOnly; src: CopyOnly) = dest.value = src.value
func `=dup`(src: DupOnly): DupOnly = DupOnly(value: src.value)
proc `=sink`(dest: var SinkOnly; src: SinkOnly) = dest.value = src.value
proc `=trace`(dest: var TraceOnly; env: pointer) = discard

var base: nil ptr Base
var place: Place
var cells: array[3, Place]
proc initPlainProc*(): int =
  {.cast(assumeSync).}:
    result = place.payload.value + cells[1].payload.value + ord(base != place.base)
