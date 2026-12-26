# An argument that is a `var` or `lent` result borrows until the call reads it;
# the arguments after it must not change what it was taken from.

type
  Item = object
    s: string
  Owner = object
    items: seq[Item]

proc clearAll(s: var seq[Item]): int =
  s = @[]
  result = 1
proc wipe(o: var Owner): int =
  result = clearAll(o.items)
proc take(x: Item; n: int) = discard
proc change(x: var Item; n: int) = discard
proc twice(x: Item; n, m: int) = discard

proc element =
  var s = @[Item(s: "a")]
  take(s[0], clearAll(s))

proc mutable =
  var s = @[Item(s: "a")]
  change(s[0], clearAll(s))

proc owner =
  var o = Owner(items: @[Item(s: "a")])
  take(o.items[0], wipe(o))

proc last =
  var s = @[Item(s: "a")]
  twice(s[0], s.len, clearAll(s))

proc forwarded(s: var seq[Item]) =
  take(s[0], clearAll(s))

element()
mutable()
owner()
last()
var g = @[Item(s: "a")]
forwarded(g)

proc itemsOf(o: Owner): var seq[Item] = o.items

proc throughResult =
  # `clearAll` writes through the result of `itemsOf`
  var o = Owner(items: @[Item(s: "a")])
  take(o.items[0], clearAll(itemsOf(o)))
