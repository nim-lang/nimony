# Elements of one container do not lie within each other, and separate fields
# and variables do not overlap.

import std/assertions

type
  O = object
    s, t: seq[string]
  View = object
    data: openArray[string]

proc theSeq(o: O): var seq[string] = o.s
proc view(s: seq[string]): View = View(data: toOpenArray(s))
proc push(x: var seq[string]; y: string) = x.add y
proc both(x, y: var string) =
  x.add "x"
  y.add "y"

proc elements =
  var s = @["a", "b"]
  var i = 0
  var j = 1
  swap(s[i], s[j])
  both(s[0], s[1])
  s[i].add s[j]
  assert s == @["bxay", "ay"]
  var g = @[@["a", "b"], @["c"]]
  push(g[i], g[j][0])
  swap(g[0][0], g[1][0])
  assert g == @[@["c", "b", "c"], @["a"]]

proc arrayOfSeqs =
  var a = [@["a"], @["b"]]
  var i = 0
  var j = 1
  swap(a[i][0], a[j][0])
  assert a[0][0] == "b" and a[1][0] == "a"

proc fields =
  var o = O(s: @["a"], t: @["b"])
  both(o.s[0], o.t[0])
  push(theSeq(o), "c")
  for x in view(o.s).data: o.t.add x
  assert o.s == @["ax", "c"] and o.t == @["by", "ax", "c"]

proc variables =
  var o = O(s: @["a"])
  var p = O(s: @["b"])
  push(theSeq(o), p.s[0])
  assert o.s == @["a", "b"]

elements()
arrayOfSeqs()
fields()
variables()
