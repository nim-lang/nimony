import std/syncio

# copied from manual:
func callme(x, y: int, s: string = "", c: char, b: bool = false) = discard

callme(0, 1, "abc", '\t', true)
callme(y=1, x=0, "abd", '\t')
callme(c='\t', y=1, x=0)
callme 0, 1, "abc", '\t'

# an argument that needs a converter, and a later overload with its parameters
# in another order (planetis-m/nimony-bugs-llms#1034)
proc order(a: string; s: openArray[int]) = echo a, s.len
proc order(s: string; a: int) = echo "other"
order(s = [1, 2], a = "x")

# a later overload without the named parameter
proc rule(p: openArray[int]; rule = 0) = echo p.len, " ", rule
proc rule(a: string) = echo "other"
rule(@[7], rule = 1)

# a generic converter is instantiated for its own argument
type Box[T] = object
  x: T
converter toBox[T](x: T): Box[T] = Box[T](x: x)
proc boxed(a: string; b: Box[int]) = echo a, b.x
proc boxed(b: string; a: int) = echo "other"
boxed(b = 4, a = "x")
