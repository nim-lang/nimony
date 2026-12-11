# An explicit seq `=copy` releases the elements it overwrites.
import std/syncio

type
  Obj = object
    freed: ptr int
  Cell = ref Obj

proc `=destroy`(x: Obj) =
  if x.freed != nil: inc x.freed[]

func `=wasMoved`(x: var Obj) = x.freed = nil

proc overwrite() =
  var freed = 0
  var d = @[Cell(freed: addr freed), Cell(freed: addr freed)]
  `=copy`(d, @[Cell(freed: nil), Cell(freed: nil)]) # same length
  echo freed
  d = @[Cell(freed: addr freed)]
  `=copy`(d, @[Cell(freed: nil), Cell(freed: nil)]) # grow (realloc)
  echo freed

overwrite()
