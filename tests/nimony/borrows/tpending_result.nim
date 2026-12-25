# A `var` or `lent` result does not conflict with what was written before it,
# with other storage, or with what is written after it was read.

type
  Item = object
    s: string

proc clearAll(s: var seq[Item]): int =
  s = @[]
  result = 1
proc grown(s: var seq[Item]): var Item =
  s.add Item(s: "new")
  result = s[0]
proc take(x: Item; n: int) = discard
proc rev(n: int; x: Item) = discard
proc change(x: var Item) = x.s.add "x"

proc other =
  var s = @[Item(s: "a")]
  var t = @[Item(s: "b")]
  take(s[0], clearAll(t))

proc earlier =
  var s = @[Item(s: "a")]
  rev(s.len, s[0])

proc ownWrite =
  # `grown` writes `s` before its result borrows it
  var s: seq[Item] = @[]
  change(grown(s))

proc afterRead =
  var s = @[Item(s: "a")]
  take(s[0], 1)
  discard clearAll(s)

proc longer(x: var string): int =
  x.add "x"
  result = x.len

proc ownPart =
  # a write to a part of what was selected leaves it where it is
  var s = @[Item(s: "a"), Item(s: "b")]
  take(s[0], longer(s[0].s))
  take(s[0], longer(s[1].s))

ownPart()
other()
earlier()
ownWrite()
afterRead()
