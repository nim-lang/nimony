proc f(groups: seq[seq[int]]): int =
  result = 0
  for g in groups:
    template phi(get: untyped): int =
      let t0 = block:
        let q {.inject.} = g[0]
        get
      t0
    result += g.len

discard f(@[@[1, 2]])
