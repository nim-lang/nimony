import std/syncio

var x = 0
var y = 0
var z = 0
((x, y), z) = ((1, 2), 3)
echo x, " ", y, " ", z
# every right-hand value is read before any destination is written
((x, y), z) = ((y, z), x)
echo x, " ", y, " ", z
var s1 = "aaaaaaaaaaaaaaaa1"
var s2 = "bbbbbbbbbbbbbbbb2"
var s3 = "cccccccccccccccc3"
((s1, s2), s3) = ((s2, s3), s1)
echo s1, " ", s2, " ", s3

proc fresh =
  # a tuple destination initializes the variables it names (llms#707)
  var a, b, c: int
  ((a, b), c) = ((4, 5), 6)
  echo a, " ", b, " ", c
fresh()
