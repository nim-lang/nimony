# A same-width `uint64 -> int` conversion can wrap into negative values, so it
# must NOT be accepted as `0 <= i`.
{.feature: "staticContracts".}

type
  Wide = object
    idx64: uint64

func badU64(s: seq[int]; w: Wide): int =
  let i = int(w.idx64)
  if i < s.len:
    result = s[i]
  else:
    result = -1
