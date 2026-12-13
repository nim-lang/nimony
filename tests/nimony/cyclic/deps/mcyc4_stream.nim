import mcyc4_dns {.cyclic.}

type
  Adapter* = ref object of RootObj
  Writer* = object
    adapter*: nil Adapter
    n*: int

func `=destroy`*(w: Writer) =
  `=destroy`(w.adapter)

func newWriter*(): Writer = Writer(n: 1)

func `=wasMoved`*(w: var Writer) {.nodestroy.} =
  w.n = 0
