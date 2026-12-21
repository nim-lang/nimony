## Insertion sort with its swap in a helper. The verifier sees `swapAt` only
## through its contract, so the contract has to say exactly what it does:
## `s == swapped(old(s), i, j)`.
##
##   nimony c src/leanback/examples/isort_swap.nim

import std/leanspec
{.feature: "externalProofs".}
verifyWithLean()

proc swapAt(s: var seq[int]; i, j: int) {.requires: 0 <= i and i < s.len and 0 <= j and j < s.len,
    ensures: s == swapped(old(s), i, j).} =
  let tmp = s[i]
  s[i] = s[j]
  s[j] = tmp

proc isort(s: var seq[int]) {.ensures: sortedRange(s, 0, s.len) and perm(s, old(s)).} =
  var i = 1
  while i < s.len:
    {.invariant: 1 <= i and sortedRange(s, 0, i) and perm(s, old(s)).}
    var j = i
    while j > 0 and s[j-1] > s[j]:
      {.invariant: 0 <= j and j <= i and i < s.len and sortedRange(s, 0, j) and
                   sortedRange(s, j, i+1) and leRanges(s, 0, j, j+1, i+1) and
                   perm(s, old(s)).}
      swapAt(s, j-1, j)
      dec j
    inc i
