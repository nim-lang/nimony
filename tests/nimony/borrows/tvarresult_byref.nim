# A `var T` or `lent T` result makes the first parameter pass-by-reference
# (#3187), so the location the routine returns is the caller's storage: a
# write through it reaches the caller and a read sees the caller's value,
# whatever the parameter's size. A `var T` result cannot borrow from a plain
# value (`int`, `array[1, int]`, ...) though, see `mut/tvarresult_plain_param`,
# unless the routine is `.establishesBorrow`.
import std/syncio

func first(x: var openArray[int]): var int = x[0]
func firstL(x: openArray[int]): lent int = x[0]

func atL(a: array[1, int]): lent int = firstL(a)
func directL(a: array[1, int]): lent int = a[0]
func atLS(s: seq[int]): lent int = firstL(s)

var va = [0]
first(va) = 5
echo va[0]

let a = [7]
echo atL(a)
echo directL(a)
echo atLS(@[11, 12])

# through a proc-typed value: the call through the pointer agrees
let pd: proc (x: var openArray[int]): var int {.nimcall.} = first
pd(va) = 12
echo va[0]

# a `lent T` never writes, so it may borrow from a `string` passed as
# `openArray` (a `var T` may not, see the errors test)
func firstC(x: openArray[char]): lent char = x[0]
func atString(s: string): lent char = firstC(s)
func viaResult(s: string): lent char =
  result = firstC(s)
type Name = object
  s: string
func head(n: Name): lent char = firstC(n.s)
func mid(s: string): lent char = toOpenArray(s, 1, 2)[0]
echo atString("abc"), viaResult("def"), head(Name(s: "hello")), mid("xyz")

# `.establishesBorrow` states that the result lies in the argument, so the first
# parameter may be a plain value
type Point = object
  x, y: int
func atX(p: Point): var int {.establishesBorrow.} = p.x
func atFirst[I, T](a: array[I, T]): var T {.establishesBorrow.} = a[low(a)]
var p = Point(x: 1, y: 2)
atX(p) = 3
inc atX(p)
var chars: array['a'..'c', int] = [1, 2, 3]
atFirst(chars) += 10
echo p.x, " ", p.y, " ", chars['a']
