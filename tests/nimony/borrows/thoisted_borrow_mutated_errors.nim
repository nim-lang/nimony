# `show(s[0], clear(s))`: `s[0]` is hoisted into a temp that points into `s`
# before `clear` runs, so the write must conflict with that pending borrow.

type Owner = object
  items: seq[string]
  n: int
proc clear(s: var seq[string]): int =
  s.shrink 0
  result = 1
proc clearI(s: var seq[int]): int =
  s.shrink 0
  result = 1
proc clearS(s: var string): int =
  s = ""
  result = 1
proc show(x: string; n: int) = discard
proc showI(x: int; n: int) = discard
proc showV(x: openArray[string]; n: int) = discard
proc swapped(n: int; x: string) = discard

proc direct =
  var s = @["a", "b"]
  show(s[0], clear(s))
proc plain =
  var s = @[1, 2]
  showI(s[0], clearI(s))
proc field =
  var o = Owner(items: @["a"])
  show(o.items[0], clear(o.items))
proc forwarded(s: var seq[string]) =
  show(s[0], clear(s))
proc nested =
  var s = @[@["a"], @["b"]]
  show(s[0][0], clear(s[0]))
proc view =
  var s = @["a", "b"]
  showV(toOpenArray(s, 0, 1), clear(s))
proc viewImplicit =
  var s = @["a", "b"]
  showV(s, clear(s))
proc element =
  var s = @["a", "b"]
  show(s[0], clearS(s[0]))
proc deeper =
  var s = @[1, 2]
  showI(s[0] + 1, clearI(s))
  showI(s[0], max(s[1], clearI(s)))
proc `[]`(o: var Owner; i: int): var string = o.items[i]
proc userIndex =
  var o = Owner(items: @["a"])
  show(o[0], clear(o.items))

proc showP(x: ptr string; n: int) = discard

proc fine(p: var seq[string]) =
  var s = @["a", "b"]
  var t = @["a"]
  show(s[0], clear(t))
  swapped(clear(s), "x")
  let first = s[0]
  show(first, clear(s))
  swap(s[0], s[1])
  s[0].add s[1]
  s[0] = s[1]
  p[0] = p[1]
  swap(p[0], p[1])
  p[0].add p[1]
  swapped(clear(p), p[0])
  # `s[0]` is read by `len` before `clear` runs
  showI(len(s[0]), clear(s))
  var os = @[Owner(items: @["a"])]
  os[0].n = clear(os[0].items)
  showP(addr s[0], clear(s)) # `addr` is unchecked

direct(); plain(); field(); nested(); view(); viewImplicit(); element(); deeper(); userIndex()
