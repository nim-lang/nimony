import mhookcyc_b {.cyclic.}

func useHolder*() =
  var h {.used.} = CycHolder[int](v: 1)
