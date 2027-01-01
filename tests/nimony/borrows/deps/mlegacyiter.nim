{.feature: "legacyBorrows".}

iterator each2*(s: seq[int]): int =
  for i in 0 ..< s.len: yield s[i]

iterator replacing*(n: int): int =
  ## Its own loop replaces what it iterates over. It is expanded into the
  ## importing module, which does not have the feature.
  var s = @[1, 2, 3]
  for x in s.each2:
    s = @[x * 10, x * 10, x * 10 + n]
    yield x
