## Insertion sort, proven correct by the Lean backend: the result is sorted
## and a permutation of the input. Needs Lean 4 (`lean` on the PATH, in
## `~/.elan/bin`, or named by `$LEAN`).
##
##   nimony c src/leanback/examples/isort.nim

import std/leanspec
{.feature: "externalProofs".}
verifyWithLean()

proc isort*(s: var seq[int]) {.ensures: sortedRange(s, 0, s.len) and perm(s, old(s)).} =
  var i = 1
  while i < s.len:
    {.invariant: 1 <= i and sortedRange(s, 0, i) and perm(s, old(s)).}
    # `s[i]` sinks to its place by swaps: `s[0 ..< j]` and `s[j .. i]` are
    # sorted, and everything left of `j` is `<=` everything right of it.
    var j = i
    while j > 0 and s[j-1] > s[j]:
      {.invariant: 0 <= j and j <= i and i < s.len and sortedRange(s, 0, j) and
                   sortedRange(s, j, i+1) and leRanges(s, 0, j, j+1, i+1) and
                   perm(s, old(s)).}
      let tmp = s[j-1]
      s[j-1] = s[j]
      s[j] = tmp
      dec j
    inc i
