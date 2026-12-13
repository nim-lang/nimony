# issue #3252: indexing a `seq` of views returns the view itself, not a
# pointer to it (`var openArray` is a view, not a `ptr`)

import std/syncio

let s = "hello"
var a: seq[openArray[char]] = @[]
a.add toOpenArray(s, 0, 1)
a.add toOpenArray(s, 2, 4)
for i in 0 ..< a.len:
  let v = a[i]
  for c in v: stdout.write c
  stdout.write ' '
  echo a[i].len
discard a[0]
echo a[1][0]

# a `var openArray` result may hand back its by-value view parameter: the copy
# of the view points at the caller's data
func byView(x: openArray[int]): var openArray[int] = x
var si = @[1, 2, 3]
echo byView(si)[2]
byView(si)[0] = 9
echo si[0]
