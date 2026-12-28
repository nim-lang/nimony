# Loops that select between two bodies by a loop-invariant test: the vectorizer
# unswitches them itself. `s[i]` tests on every iteration whether the string is
# short enough to be stored inline.

import std / syncio

proc make(n: int): string =
  result = ""
  for i in 0 ..< n: result.add char(200 - i mod 150)

proc sumChars(txt: string): int {.noinline.} =
  result = 0
  for i in 0 ..< txt.len:
    result += int(txt[i])

proc sumFrom(txt: string; first, last: int): int {.noinline.} =
  # the entry guard is not `i < txt.len`
  result = 1000
  for i in first .. last - 1:
    result += int(txt[i])

proc expected(n: int): int =
  result = 0
  for i in 0 ..< n: result += 200 - i mod 150

# around the inline limit and around multiples of the vector width
var bad = 0
for n in 0 .. 200:
  if sumChars(make(n)) != expected(n): inc bad
echo bad, " ", sumChars(make(5000)) - expected(5000)
echo sumFrom(make(100), 3, 90) - 1000 - (expected(90) - expected(3)), " ",
     sumFrom(make(100), 9, 9), " ", sumFrom(make(10), 2, 10)

# two strings: two tests, any combination of short and long

proc sumBoth(a, b: string; n: int; x, y: var int) {.noinline.} =
  var p = 0
  var q = 0
  for i in 0 ..< n:
    p += int(a[i])
    q += int(b[i])
  x = p
  y = q

for (la, lb) in [(14, 14), (14, 80), (80, 14), (80, 80)]:
  let n = min(la, lb)
  var x = 0
  var y = 0
  sumBoth(make(la), make(lb), n, x, y)
  echo x - expected(n), " ", y - expected(n)

# the temp the test reads is used again: it has to survive

proc sumAndLen(txt: string; last: var int): int {.noinline.} =
  result = 0
  for i in 0 ..< txt.len:
    let n = txt.len
    if n > 50: result += int(txt[i])
    else: result += 1
    last = n

var last = 0
echo sumAndLen(make(100), last) - expected(100), " ", last
echo sumAndLen(make(40), last), " ", last

# the string changes under the loop, so nothing about it is invariant

proc sumGrowing(txt: var string): int {.noinline.} =
  result = 0
  for i in 0 ..< 40:
    result += int(txt[i])
    txt.add 'x'

var growing = make(10)
echo sumGrowing(growing) - expected(10) - 30 * int('x'), " ", growing.len

# a fill in a nested loop: its scalar remainder is a loop like any other, and
# must not be taken for one to vectorize

proc fillRows(c: ptr UncheckedArray[float64]; n, w: int) {.noinline.} =
  for j in 0 ..< 3:
    let o = j * w
    for i in 0 ..< n:
      c[o+i] = 2.0

var c = default(array[40, float64])
fillRows(cast[ptr UncheckedArray[float64]](addr c[0]), 12, 13)
var total = 0.0
for x in c: total = total + x
echo c[0], " ", c[37], " ", c[12], " ", total
