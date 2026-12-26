# `var T` results of one value are locations of it like any other.

type
  O = object
    s: seq[int]
    names: seq[string]

proc theSeq(o: O): var seq[int] = o.s
proc elem(o: O): var int = o.s[0]
proc grow(x: var seq[int]; y: var int) =
  x.add 1
  y = 42
proc growBy(x: var seq[string]; y: string) = x.add y
proc allNames(o: O): var seq[string] = o.names

proc bothMutable =
  var o = O(s: @[7])
  grow(theSeq(o), elem(o))

proc resultAndElement =
  var o = O(s: @[7])
  grow(theSeq(o), o.s[0])

proc resultAndRead =
  var o = O(names: @["a"])
  growBy(allNames(o), o.names[0])

bothMutable()
resultAndElement()
resultAndRead()

proc replace(x: var string; y: string) =
  x = "b"
  discard y.len

proc sameElement =
  # with one index there are no two elements
  var s = @["a", "b"]
  let i = 1
  replace(s[0], s[0])
  replace(s[i], s[i])
  swap(s[i], s[i])
  replace(s[i], s[0])
