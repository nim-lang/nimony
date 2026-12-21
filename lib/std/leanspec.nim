## Specifications for the Lean verification backend (`src/leanback`).
##
## A module that imports this one and says `verifyWithLean()` is verified when
## it is compiled: every routine's contracts, loop invariants, index checks and
## integer overflows become theorems that Lean proves. The predicates below are
## *spec functions*: their Nim bodies make them executable, but the prover only
## sees the Lean definition named by their `lean` pragma.

{.feature: "externalProofs".}

template lean*(name: string) {.pragma.}
  ## Binds a spec function to the Lean definition `name`.

func old*[T](x: T): T {.semantics: "old".} = x
  ## In an `ensures` or a loop invariant: the value `x` had on entry to the
  ## routine. `system.old` covers `int` only.

func sortedRange*(s: seq[int]; lo, hi: int): bool {.lean: "Nimony.SortedRange".} =
  ## `s[lo ..< hi]` is sorted ascending (positions outside `s` are ignored).
  result = true
  var i = max(lo, 0) + 1
  while i < min(hi, s.len):
    if s[i-1] > s[i]: result = false
    inc i

func leRanges*(s: seq[int]; lo1, hi1, lo2, hi2: int): bool {.lean: "Nimony.LeRanges".} =
  ## Every element of `s[lo1 ..< hi1]` is `<=` every element of `s[lo2 ..< hi2]`.
  result = true
  var a = max(lo1, 0)
  while a < min(hi1, s.len):
    var b = max(lo2, 0)
    while b < min(hi2, s.len):
      if s[a] > s[b]: result = false
      inc b
    inc a

func perm*(a, b: seq[int]): bool {.lean: "Nimony.Perm".} =
  ## `a` is a permutation of `b`.
  result = a.len == b.len
  var i = 0
  while result and i < a.len:
    var ca = 0
    var cb = 0
    var j = 0
    while j < a.len:
      if a[j] == a[i]: inc ca
      if b[j] == a[i]: inc cb
      inc j
    if ca != cb: result = false
    inc i

func swapped*(s: seq[int]; i, j: int): seq[int] {.lean: "Nimony.swapped".} =
  ## `s` with the elements at `i` and `j` exchanged (when both are in range).
  result = s
  if i >= 0 and i < s.len and j >= 0 and j < s.len:
    let tmp = result[i]
    result[i] = result[j]
    result[j] = tmp

template verifyWithLean*() =
  ## Routes the module through the Lean backend. The module is verified when
  ## it is compiled; a contract Lean cannot prove fails the build.
  {.build("nim c -d:release", "${path}/../../src/leanback/leanback.nim",
          "", "", "shoggoth").}
