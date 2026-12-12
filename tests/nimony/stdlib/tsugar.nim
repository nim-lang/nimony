# issue #3234: `collect` fills in the initializer's type parameters from the
# type of the collected expression, through `typeof` of the `for` loop.

import std/[sugar, syncio, sets, tables]

let xs = collect(newSeq, for i in 1 .. 3: i * 2)
echo $xs

let evens = collect:
  for i in 1 .. 4:
    if i mod 2 == 0:
      $i
echo $evens

let sums = collect(newSeqOfCap(4)):
  for i in 0 ..< 2:
    for j in 0 ..< 2:
      let k = i + j
      float(k)
echo sums.len, " ", sums[3]

let kinds = collect:
  for i in 0 ..< 3:
    case i
    of 0: 'a'
    else: 'b'
echo $kinds

let nested = collect:
  for i in 1 .. 2:
    collect(for j in 1 .. i: i * j)
echo $nested

let s = collect(initHashSet):
  for i in [1, 2, 2, 3]: {i}
echo s.len, " ", 2 in s

let t = collect:
  for i in 1 .. 3: {i: $i}
echo t.len, " ", t.getOrDefault(2)

let explicit = collect(newSeq[int]()):
  for i in 1 .. 2: i
echo $explicit

