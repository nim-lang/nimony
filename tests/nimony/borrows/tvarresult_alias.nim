# Elements of one container do not lie within each other, and separate fields
# and variables do not overlap.

type
  O = object
    s, t: seq[string]

proc theSeq(o: O): var seq[string] = o.s
proc push(x: var seq[string]; y: string) = x.add y
proc both(x, y: var string) =
  x.add "x"
  y.add "y"

proc elements =
  var s = @["a", "b"]
  swap(s[0], s[1])
  var i = 0
  var j = 1
  both(s[i], s[j])
  s[i].add s[j]

proc fields =
  var o = O(s: @["a"], t: @["b"])
  both(o.s[0], o.t[0])
  push(o.s, o.t[0])

proc variables =
  var o = O(s: @["a"])
  var p = O(s: @["b"])
  push(theSeq(o), p.s[0])

elements()
fields()
variables()
