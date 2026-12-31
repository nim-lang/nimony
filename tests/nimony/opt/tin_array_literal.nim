# nimony#3746: `x in [a, b, c]` becomes `x == a or x == b or x == c`. The
# elements and `x` are still evaluated once, in order, before any comparison.
import std / [syncio, assertions]

type
  Color = enum red, green, blue
  Point = object
    x, y: int
  Named = object
    name, alias: string
    id: int
  Node = ref object
    named: Named

func `==`(a, b: Point): bool = a.x == b.x # not the structural one
func `==`(a, b: Color): bool = ord(a) mod 2 == ord(b) mod 2

proc eff(x: int): int =
  echo "eff ", x
  result = x

proc effs(s: string): string =
  echo "effs ", s
  result = s & "!"

proc bump(counter: var int): int =
  counter = counter + 1
  result = counter

proc literalFirst(): bool =
  # the literal is read before the needle runs
  var counter = 1
  result = bump(counter) notin [counter, 100]

proc ints(x: int): bool = x in [1, 5, 9]
proc notInts(x: int): bool = x notin [1, 5, 9]
proc small(x: int8): bool = x in [1'i8, -2'i8]
proc chars(c: char): bool = c in ['a', 'z']
proc floats(f: float): bool = f in [1.5, 2.5]
proc strs(s: string): bool = s in ["a", "bc", "a string that is not short"]
proc concat(s, a, b: string): bool = s in [a & "1", b, a & b]
proc fields(n: var Named; s: string): bool = s in [n.name, n.alias]
proc fieldNeedle(n: Node): bool = n.named.name in ["x", n.named.alias]
proc one(x: int): bool = x in [7]
proc colors(c: Color): bool = c in [green]
proc points(p: Point): bool = p in [Point(x: 1, y: 2), Point(x: 3, y: 4)]
proc tuples(t: (int, string)): bool = t in [(1, "a"), (2, "b")]
proc refs(a, b, c: Node): bool = a in [b, c]
proc seqElems(s: seq[int]): bool = s[0] in [s[1], s[2] + 1]
proc shortCircuit(x: int): bool = x > 0 and x in [eff(1), 2]

assert ints(1) and ints(5) and ints(9) and not ints(2)
assert notInts(2) and not notInts(9)
assert small(-2) and not small(2)
assert chars('z') and not chars('b')
assert floats(2.5) and not floats(2.0)
assert strs("a") and strs("bc") and strs("a string that is not short") and not strs("b")
assert concat("a1", "a", "b") and concat("b", "a", "b") and concat("ab", "a", "b")
assert not concat("a", "a", "b")
var named = Named(name: "n", alias: "al", id: 1)
assert fields(named, "n") and fields(named, "al") and not fields(named, "")
assert fieldNeedle(Node(named: Named(name: "x", alias: "", id: 0)))
assert fieldNeedle(Node(named: Named(name: "q", alias: "q", id: 0)))
assert not fieldNeedle(Node(named: Named(name: "q", alias: "r", id: 0)))
assert one(7) and not one(8)
assert colors(green) and not colors(blue)
assert points(Point(x: 3, y: 100)) and not points(Point(x: 2, y: 2))
assert tuples((2, "b")) and not tuples((2, "a"))
let n1 = Node(named: named)
let n2 = Node(named: named)
assert refs(n1, n2, n1) and not refs(n1, n2, n2)
assert seqElems(@[4, 1, 3]) and not seqElems(@[4, 1, 4])

# every element and the needle run exactly once, even if the first one matches
assert eff(1) in [eff(1), eff(2), eff(3)]
assert effs("b") notin [effs("a"), effs("c")]
assert not shortCircuit(0)
assert shortCircuit(2)

assert literalFirst()

proc loop(): int =
  result = 1
  while result in [1, 2, 3]: inc result
assert loop() == 4

proc branches(s: string): int =
  if s in ["a", "b"]: result = 1
  elif s in ["c", "d"]: result = 2
  else: result = 3
echo branches("b"), branches("d"), branches("e")
