import std / [syncio, macros]

# A sum type declared in an `untyped` argument: nimsem checks the argument
# before it knows that the callee takes it as written, and must forget the
# hidden `anum` and the branch constructors that this check declared (#3416).

macro passthrough(body: untyped): untyped =
  result = body

template same(body: untyped): untyped = body

passthrough:
  type
    Shape = object
      case
      of Circle:
        r: int
      of Square:
        side: int

same:
  type
    Op = object
      case
      of Add:
        a, b: int
      of Neg:
        x: int

let s: Shape = Circle(r: 2)
case s
of Circle(r): echo r
of Square(side): echo side

proc main() =
  # inside a routine the leftover constructors made these ambiguous
  let q = Square(side: 5)
  case q
  of Circle(r): echo r
  of Square(side): echo side * side
  let o = Add(a: 3, b: 4)
  case o
  of Add(a, b): echo a + b
  of Neg(x): echo -x

main()
