
import std / [assertions, syncio, tables]
import deps / [m3105, mlistener]

template onChanged(x: var Listener, field: untyped, name: string): untyped =
  echo name, " changed to ", field

var p = Listener(i: 1, s: "a")
p.i = 2
p.s = "b"
p.i = 3

func checkGenericHooks() =
  var listeners = mkListeners()
  listeners.add Listener(i: 8, s: "second")
  let values = mk()
  var table = initTable[string, string]()
  table["a"] = "b"
  assert listeners.len == 2
  assert listeners[0].i == 7
  assert listeners[0].s == "first"
  assert listeners[1].i == 8
  assert listeners[1].s == "second"
  assert values[0].x == 1
  assert table.getOrDefault("a") == "b"

checkGenericHooks()

# The module a plugin returns is checked again: its generic calls name their
# instances by then, and the generic must not compete with them.
type Source = object
  n: int

proc make[T: HasDefault](s: Source): T = default(T)
proc first[T](s: Source; x: T): T = x

proc total(s: Source): int =
  result = make[int](s)
  let one: int = s.first(1)
  result = result + one

echo "total ", total(Source(n: 1))
