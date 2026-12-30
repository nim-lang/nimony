# `a[^i]` can be written only where `a[index]` can
proc bump(x: var int) = x += 100
proc make(): array[3, int] = [1, 2, 3]

let a = [1, 2, 3]
a[^1] += 1
bump a[^2]

const c = [1, 2]
inc c[^1]

proc viaValue(x: array[3, int]) =
  x[^1] += 1

proc viaView(x: openArray[int]) =
  x[^1] += 1
  bump x[^2]

make()[^1] += 1
