import std / syncio

# A sum type's hidden `anum` follows the declaration that owns it, and its
# branch constructors are declared in the scope the type is in (#3416).

type
  Holder = object
    s: Early   # used before its declaration: checked early

  Early = object
    case
    of Small:
      a: int
    of Big:
      b: string

  Box[T] = object
    case
    of Full:
      val: T
    of Empty:
      discard

proc local1(): int =
  type
    Tok = object
      case
      of Num:
        n: int
      of Word:
        w: string
  let t = Num(n: 41)
  case t
  of Num(n): result = n + 1
  of Word(w): result = w.len

proc local2(): int =
  # the same branch names in another routine: not ambiguous
  type
    Tok = ref object
      case
      of Num:
        n: int
      of Word:
        w: string
  let t = Word(w: "abc")
  case t
  of Num(n): result = n
  of Word(w): result = w.len

proc inGeneric[T](x: T): int =
  type
    Tok = object
      case
      of Num:
        n: T
      of Word:
        w: string
  let t = Num(n: x)
  case t
  of Num(n): result = int(n)
  of Word(w): result = w.len

let h = Holder(s: Big(b: "hello"))
case h.s
of Small(a): echo a
of Big(b): echo b

let bx = Full(val: 7)
case bx
of Full(val): echo val
of Empty: echo "empty"

echo local1()
echo local2()
echo inGeneric(5)
echo inGeneric(6'i32)
