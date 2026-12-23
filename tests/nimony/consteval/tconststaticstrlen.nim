import std/assertions

type Wide[S: static string] = array[S.len + 1, uint16]

proc toWide[S: static string](): Wide[S] =
  result = default(Wide[S])
  for i in 0 ..< S.len:
    result[i] = uint16(ord(S[i]))

const X = toWide["abc"]()
assert X.len == 4 and X[0] == 97'u16 and X[3] == 0'u16
