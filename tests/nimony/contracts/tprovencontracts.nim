# The *positive* side of `.requires` checking: every contract these call sites
# carry must be proven, which is the default. It is the regression test for the
# machinery that makes
# the ordinary shapes provable — derived locations (`s.len` is a location, not
# an opaque call), transparent-accessor look-through (`len(s)` and the `s.len`
# written inside `seqimpl` are one location), and the range a `for` loop
# variable takes, which comes from the iterator's own `.ensures` because an
# inline iterator is not inlined until long after this analysis runs.

{.feature: "staticContracts".}

import std/assertions

func needsPositive(x: int) {.requires: x > 0.} =
  discard x

func literals =
  needsPositive(2)
  needsPositive(high(int))

func fromAGuard(y: int) =
  if y > 0:
    needsPositive(y)

func fromAnEqualityGuard(y: int) =
  if y == 7:
    needsPositive(y)

func fromALocal =
  let y = 5
  needsPositive(y)

func seqIndexUnderAGuard(s: seq[int]; i: int): int =
  result = 0
  if i >= 0 and i < s.len:
    result = s[i]

func seqIndexInAForLoop(s: seq[int]): int =
  result = 0
  for i in 0 ..< s.len:
    result = result + s[i]

func stringIndexInAForLoop(s: string): int =
  result = 0
  for i in 0 ..< s.len:
    result = result + ord(s[i])

func openArrayIndexInAForLoop(s: openArray[int]): int =
  result = 0
  for i in 0 ..< s.len:
    result = result + s[i]

func inclusiveRange(s: seq[int]): int =
  result = 0
  for i in 0 .. s.len - 1:
    result = result + s[i]

func elementWritesKeepTheBound(s: var seq[int]) =
  # writing elements leaves `s.len` alone, so the bound read at loop entry
  # still describes it (#2765)
  for i in 0 ..< s.len:
    s[i] = s[i] + 1

func contractIsAssumedInTheBody(x: int) {.requires: x > 0.} =
  # A body may assume its own precondition: every call site had to discharge it.
  needsPositive(x)

literals()
fromAGuard(1)
fromAnEqualityGuard(7)
fromALocal()
assert seqIndexUnderAGuard(@[1, 2, 3], 1) == 2
assert seqIndexInAForLoop(@[1, 2, 3]) == 6
assert stringIndexInAForLoop("") == 0
assert openArrayIndexInAForLoop([4, 5]) == 9
assert inclusiveRange(@[1, 2]) == 3
var bumped = @[1, 2]
elementWritesKeepTheBound(bumped)
assert bumped == @[2, 3]
contractIsAssumedInTheBody(1)

# A disequality is a fact (llms#673): from a `!=` guard, from the false path of
# `==` (an early exit), and from a precondition. For an unsigned value it is a
# strict lower bound.
proc needsNonZero(x: int) {.requires: x != 0.} =
  discard x

proc needsPositiveU(x: uint) {.requires: x > 0'u.} =
  discard x

proc fromADisequalityGuard(y: int) =
  if y != 0:
    needsNonZero(y)

proc fromAnEarlyExit(y: int) =
  if y == 0: return
  needsNonZero(y)

proc unsignedNonZero(y: uint) =
  if y != 0'u:
    needsPositiveU(y)

proc disequalityIsAssumedInTheBody(x: int) {.requires: x != 0.} =
  needsNonZero(x)

fromADisequalityGuard(1)
fromAnEarlyExit(1)
unsignedNonZero(1'u)
disequalityIsAssumedInTheBody(1)

func ensuresCarriesToTheCallSite(s: string; q: seq[int]): int =
  # `len` states `0 <= result` with a pragma rather than with a `Natural` return
  # type: the type would change what `var x = len(s)` infers, the pragma only
  # states the fact. `assumeEnsures` reads it at the call site.
  var a: Natural = 0
  var b: Natural = 0
  a = len(s)
  b = q.len
  result = a + b

assert ensuresCarriesToTheCallSite("ab", @[1]) == 3

func setPos(x: var int) {.ensures: x >= 0.} =
  if x < 0: x = 0

proc ensuresAboutAVarArgument(a: int) =
  # what the callee's `ensures` states about its `var` parameter holds for the
  # argument after the call (fuzzers#81)
  var i = a
  setPos(i)
  {.assert: i >= 0.}

ensuresAboutAVarArgument(-4)
