type
  QObject* {.inheritable.} = object

func `=wasMoved`*(x: var QObject) {.nodestroy, inline.} = zeroMem(addr x, sizeof(x))
func `=destroy`*(self: var QObject) =
  discard

func `=sink`*(dest: var QObject, source: QObject) =
  discard

proc `=copy`*(dest: var QObject, source: QObject) {.error.}
