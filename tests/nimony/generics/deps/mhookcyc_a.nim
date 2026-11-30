import mhookcyc_b {.cyclic.}

proc useHolder*() =
  var h {.used.} = CycHolder[int](v: 1)
